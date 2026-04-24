package net.metrosystems.ufm.stockassignment.entity

import java.lang.{Boolean => JBoolean}
import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil.getDate
import net.metrosystems.base.util.DateUtil.getQueryDate
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.DateUtil

@serializable 
case class StockAssignSelectedEntity(
    var projektID: Int,
    var assrtName: String, 
    var puar: Int,
    var orderDay: Date,
    var deliveryDaySID: String, //Date string 
    var cutOffTime: String, 
    var artWithQuant: JBoolean,
    var storesWithQuant: JBoolean,
    var quantityGap: String,
    var sgNo: String,
    var artNo: String,
    var subSysNo: String,
    var merchGrp: String,
    var artDesc: String,
    var remStockCriteria: String,
    var selDC:String,
    var delDayDc:Option[Date] = None) {
	
	private var loggedInUsrID = ""
	private var projVlXdId = -1
  var excludeExpArticles = false
  var pageNo:Int=0
		
	/* To get the where clause based on the selected filter values */
	def getParamWhereClause(exartStr:String = null): StringBuffer = {
		var resultQuery = new StringBuffer()
		
		resultQuery.append(" and zb_pred.bestell_typ = ?")
		/* Mandatory parameters are order day and project id */
		resultQuery.append(" AND zb_pred.BESTELL_DAT = trunc(?) and zpax.PROJEKT_XD_ID =zb_pred.PROJEKT_XD_ID AND zpax.PROJEKT_XD_ID =?")
		/*consider the validity in project article other wise chance of getting duplicate records*/
		resultQuery.append(" and zb_pred.BESTELL_DAT between zpax.gueltig_ab and zpax.gueltig_bis ")
		
    if(selDC != null && selDC.nonEmpty) { resultQuery.append(" and  zb_pred.lager_lief_nr = ?") }
		if(deliveryDaySID != null && !deliveryDaySID.trim().equals("")) {
			resultQuery.append(" AND zb_pred.liefer_dat = trunc(?)" )
		}		
		if(cutOffTime != null && !cutOffTime.trim().equals("")) {
			if(cutOffTime.trim().equals("1+2")) resultQuery.append(" AND zb_pred.erste_zweite_lief_kz in (?,?) ")
			else resultQuery.append(" AND zb_pred.erste_zweite_lief_kz =?")
		}
		
		if(excludeExpArticles) {resultQuery.append(" and (NVL(zbv.STATUS_EXPORT_MDLS,'NEW') in ('NEW'))")
      //resultQuery.append(" and ((zbv.akt_menge_1 > 0 or zbv.akt_menge_2 > 0 or zbv.akt_menge_3 > 0 or zbv.akt_menge_4 > 0)  ")
     // resultQuery.append(" or(zbv.soll_menge_1 > 0 or zbv.soll_menge_2 > 0 or zbv.soll_menge_3 > 0 or zbv.soll_menge_4 > 0))")
    }
    
		
		if(exartStr!=null && !(exartStr.trim().equals("")) ) {
		/* If artNo filter has given, in additional filter criteria */
	 resultQuery.append(" and zbv.art_nr in (" + doSplit(exartStr) + ") ")
		
		  
		}else {
		
		/* If article with quantity is selected */
		if(artWithQuant) {
			//Filter is moved to scala
			//resultQuery.append(" AND (nvl(zbv.akt_menge_1, 0) + nvl(zbv.akt_menge_2, 0) + nvl(zbv.akt_menge_3, 0) + nvl(zbv.akt_menge_4, 0)) > 0 ")
		}		
		/* If store with quantity is selected */
		if(storesWithQuant) {
			resultQuery.append(" AND (nvl(zbv.soll_menge_1, 0) + nvl(zbv.soll_menge_2, 0) + nvl(zbv.soll_menge_3, 0) + nvl(zbv.soll_menge_4, 0)) > 0 ")
		}		
		
		/* If sgNo filter has given, in additional filter criteria */
		if(sgNo != null && !(sgNo.trim().equals(""))) {
			if(sgNo.split("[ ,;]+").contains("0")) {
				resultQuery.append(" and (cfa.SGNR is null  or cfa.SGNR in (" + doSplit(sgNo) + ")) ")
			} else {
				resultQuery.append(" and cfa.SGNR in (" + doSplit(sgNo) + ") ")
			}
		}		
		
		/* If artNo filter has given, in additional filter criteria */
		if(artNo != null && !(artNo.trim().equals(""))) resultQuery.append(" and zbv.art_nr in (" + doSplit(artNo) + ") ")
		
		/* If subsysArtNo has given, in additional filter criteria */
		if(subSysNo != null && !(subSysNo.trim().equals(""))) resultQuery.append(" and zbv.subsys_art_nr in (" + doSplit(subSysNo) + ") ")
		
		if(isRemStockCriteriaExists) {
			//Filter is moved to scala
			//resultQuery.append(" and DECODE(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) " +  remStockCriteria.trim + " ")  
		}
	}		
		//if(stHierLfdStr != null && !(stHierLfdStr.trim().equals(""))) resultQuery.append(" and zb_pred.hier_lfd in (" + stHierLfdStr + ") ")
		
		resultQuery
	}//end of getWhereClause		
	
	/* To get the where clause based on the selected filter values for art exchange */
	def getParamWhereClauseForArtExchange(exartStr:String = null, isAutoArtExchange: Boolean = false): StringBuffer = {
		var resultQuery = new StringBuffer()
		
		resultQuery.append(" and zb_pred.bestell_typ = ?")
		/* Mandatory parameters are order day and project id */
		resultQuery.append(" AND zb_pred.BESTELL_DAT = trunc(?)  AND zb_pred.PROJEKT_XD_ID =?")
		/*consider the validity in project article other wise chance of getting duplicate records*/
		//resultQuery.append(" and zb_pred.BESTELL_DAT between zpax.gueltig_ab and zpax.gueltig_bis ")
		
    if(selDC != null && selDC.nonEmpty) { resultQuery.append(" and  zb_pred.lager_lief_nr = ?") }
		if(deliveryDaySID != null && !deliveryDaySID.trim().equals("")) {
			resultQuery.append(" AND zb_pred.liefer_dat = trunc(?)" )
		}		
		if(cutOffTime != null && !cutOffTime.trim().equals("")) {
			if(cutOffTime.trim().equals("1+2")) resultQuery.append(" AND zb_pred.erste_zweite_lief_kz in (?,?) ")
			else resultQuery.append(" AND zb_pred.erste_zweite_lief_kz =?")
		}
		
		if(excludeExpArticles) {resultQuery.append(" and (NVL(zbv.STATUS_EXPORT_MDLS,'NEW') in ('NEW'))")
      //resultQuery.append(" and ((zbv.akt_menge_1 > 0 or zbv.akt_menge_2 > 0 or zbv.akt_menge_3 > 0 or zbv.akt_menge_4 > 0)  ")
     // resultQuery.append(" or(zbv.soll_menge_1 > 0 or zbv.soll_menge_2 > 0 or zbv.soll_menge_3 > 0 or zbv.soll_menge_4 > 0))")
    }
    
		
		if(exartStr!=null && !(exartStr.trim().equals("")) && isAutoArtExchange) {
		/* If artNo filter has given, in additional filter criteria */
	 resultQuery.append(" and zbv.art_nr in (" + doSplit(exartStr) + ") ")
		
		  
		}else {
		
		/* If article with quantity is selected */
		if(artWithQuant) {
			//Filter is moved to scala
			//resultQuery.append(" AND (nvl(zbv.akt_menge_1, 0) + nvl(zbv.akt_menge_2, 0) + nvl(zbv.akt_menge_3, 0) + nvl(zbv.akt_menge_4, 0)) > 0 ")
		}		
		/* If store with quantity is selected */
		if(storesWithQuant) {
			resultQuery.append(" AND (nvl(zbv.soll_menge_1, 0) + nvl(zbv.soll_menge_2, 0) + nvl(zbv.soll_menge_3, 0) + nvl(zbv.soll_menge_4, 0)) > 0 ")
		}		
		
		/* If sgNo filter has given, in additional filter criteria */
		if(sgNo != null && !(sgNo.trim().equals(""))) {
			if(sgNo.split("[ ,;]+").contains("0")) {
				resultQuery.append(" and (zpax.sortierung is null  or zpax.sortierung in (" + doSplit(sgNo) + ")) ")
			} else {
				resultQuery.append(" and zpax.sortierung in (" + doSplit(sgNo) + ") ")
			}
		}		
		
		/* If artNo filter has given, in additional filter criteria */
		if(artNo != null && !(artNo.trim().equals(""))) resultQuery.append(" and zbv.art_nr in (" + doSplit(artNo) + ") ")
		
		/* If subsysArtNo has given, in additional filter criteria */
		if(subSysNo != null && !(subSysNo.trim().equals(""))) resultQuery.append(" and zbv.subsys_art_nr in (" + doSplit(subSysNo) + ") ")
		
		if(isRemStockCriteriaExists) {
			//Filter is moved to scala
			//resultQuery.append(" and DECODE(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) " +  remStockCriteria.trim + " ")  
		}
	}		
		//if(stHierLfdStr != null && !(stHierLfdStr.trim().equals(""))) resultQuery.append(" and zb_pred.hier_lfd in (" + stHierLfdStr + ") ")
		
		resultQuery
	}//end of getParamWhereClauseForArtExchange		
	
	/**
	 * To get the spit string 
	 * Ex: 1, 2; 3  Will get 1,2,3 string  
	 */
	def doSplit(strParam: String): String = {
		var res = new StringBuffer()		
		val wordsArray = strParam.split("[ ,;]+")    
		for(word <- wordsArray) res.append(word + ",")		
		res.deleteCharAt(res.lastIndexOf(","))		
		res.toString()
	}
	
	/* To know whether the Remaining stock criteria (=0 or >0 or <0 )is selected*/
	def isRemStockCriteriaExists(): Boolean = (remStockCriteria != null && !(remStockCriteria.trim().equals(""))) 	
	
	/* To set the logged in user id */
  def loggedInUserID = loggedInUsrID
	def loggedInUserID_=(s: String): Unit = {		
		loggedInUsrID = s
	}  
	
	def projetVlXdId = projVlXdId
	def projetVlXdId_=(i: Int): Unit = {		
		projVlXdId = i
	}  

	
	def getExArtWhereClause: StringBuffer = {
		var resultQuery = new StringBuffer()
		if(orderDay != null)  {
			//resultQuery.append("  TO_NUMBER(SUBSTR(TO_CHAR( \'"+DateUtil.toSqlDate(orderDay)+"\'  , 'YYYY'),0,3) || '000000000') " )
			
			resultQuery.append("  TO_NUMBER(SUBSTR(TO_CHAR( to_date( \'"+ DateUtil.toSqlDate(orderDay)+"\','yyyy-mm-dd' )   , 'YYYY'),0,3) || '000000000') " )
			
			 
		}					
	resultQuery			
} // end of getExArtWhereClause
	
  var stHierLfdStr = ""  //OIImport functionality
  var distType  = RootAppConstants.STAS_TYP
}//end of entity class.