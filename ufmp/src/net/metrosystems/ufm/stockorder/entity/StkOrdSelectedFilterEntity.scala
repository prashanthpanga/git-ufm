package net.metrosystems.ufm.stockorder.entity

import java.lang.{Boolean => JBoolean}
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ArrayBuffer
import net.metrosystems.base.util.DateUtil.{getNextDayDate, getQueryDate}
import net.metrosystems.ufm.common.util.UFMUtils
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable 
case class StkOrdSelectedFilterEntity(
									    var puar:           Int,
									    var projektID:      Int,
									    var assrtName:      String,
									    var dcNr: 	        String,      // list of dcNr
									    var suppNr:         String,    // list of suppNr 
									    var suppName:       String,
									    var sgNr:           String,    
									    var artNr:          String,   
									    var subSysNr:       String,    
									    var artDesc:        String,
                    				    var  merGroupId:  String,
									    var remStkCriteria: String,
									    var ordDay: Date =  null,
									    var DelDayFrom: 	Date, //Date string 
									    var DelDayUntil:    Date, //Date string 
									    var dcList: ArrayBuffer[String] =  ArrayBuffer[String] (),  //  DC list
									    var checkAll:       JBoolean = true,
									    var dayEnt: WeekDays = WeekDays(true,true,true,true,true,true,true),
									    var country:        String = null
									) 
 {
	
	private var loggedInUsrID = ""
	private var projVlXdId = -1
	var puarId =0
	
  var paramEntity=""
	/* Link from STAS, start */
	var isFromSTAS = false
	var artDCGapQtyMap:HashMap[ArtVarGeb, ListBuffer[(Int, Float)]] = _
	/* end */
	
	/* To get the where clause based on the selected filter values */
	def getDelDayOrdParamWhereClause(blnReport: Boolean): StringBuffer  = {

	    var resultQuery = new StringBuffer()
		var weekDays    = new StringBuffer()
	   /*
		* This sub query will execute only when projektID is not null
		* This will improve performance.
 	    */		
		if( projektID !=0 ) {
		
		  resultQuery.append(" AND zb.PROJEKT_VL_XD_ID in ( select zpv.PROJEKT_VL_XD_ID "
							+ " from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp "
                            + " where  zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID " 
                            + " and zp.status != \'CLO\'"
                            + " and zp.PROJEKT_XD_ID = "+ projektID 
                            + " )"
                          )
		}
		
	   /*
		* list of DcNr
  	    */
		if(dcNr != null && !dcNr.trim().equals("")) {
			resultQuery.append(" and zb.LAGER_LIEF_NR   in (" + UFMUtils.doSplit(dcNr) + ") " )
		}  
		
	   /*
		* Supplier Number Filter
		*/
		if(suppNr != null && !suppNr.trim().equals("")) {
			resultQuery.append(" and to_number(zb.LIEF_NR) in (" + UFMUtils.doSplit(suppNr) + ") "  )
		} 
		
	   /* 
		* Article  filter  
		*/
		if(artNr != null && !(artNr.trim().equals(""))) resultQuery.append(" and zlb.art_nr in (" + UFMUtils.doSplit(artNr) + ") ")

	   /*  
		* SubsysArtNr Filter
		*/
		if(subSysNr != null && !(subSysNr.trim().equals(""))) resultQuery.append(" and zlb.subsys_art_nr in (" + UFMUtils.doSplit(subSysNr) + ") ")
		
	   /*
		* Supplier Name Filter
		*/
  	    if(suppName != null && !suppName.trim().equals("")) {
		  resultQuery.append(" and upper(ll.MATCH_NAME) LIKE \'"+suppName.trim().toUpperCase()+"\' "  )
	     }
		
		
	   /*
	  	* For store report, below  where clause is not required
	  	*/
		if(!blnReport ) {

		   /*
			* DelDayFrom and DelDayUntil are given
			*/
			if(DelDayFrom != null ) {
			  if(DelDayUntil != null ) {
			    resultQuery.append(" AND zb.liefer_dat between  \'" + getQueryDate(DelDayFrom) + "\'" + " AND \'" + getQueryDate(DelDayUntil) + "\'"  )
			  }else{
			    resultQuery.append(" AND zb.liefer_dat = \'" + getQueryDate(DelDayFrom) + "\'" )
			  }
			}else if(DelDayUntil != null ){
			  resultQuery.append(" AND zb.liefer_dat = \'" + getQueryDate(DelDayUntil) + "\'"  )
			}else{
			
			 /*
			  * if DelDayFrom and DelDayUntil  both are null then get the data for  sysdate+1 
			  */
			  resultQuery.append(" AND zb.liefer_dat = \'" + getQueryDate(getNextDayDate()) + "\'" )
			}
			
			
		   /*
			* get the data for the given week day.
			*/
		    /*	if (dayEnt.mon )  weekDays.append("\'"+"MON"+"\' ,")
			if (dayEnt.tue )  weekDays.append("\'"+"TUE"+"\' ,")
			if (dayEnt.wed )  weekDays.append("\'"+"WED"+"\' ,")
			if (dayEnt.thu )  weekDays.append("\'"+"THU"+"\' ,")
			if (dayEnt.fri )  weekDays.append("\'"+"FRI"+"\' ,")
			if (dayEnt.sat )  weekDays.append("\'"+"SAT"+"\' ,")
			if (dayEnt.sun )  weekDays.append("\'"+"SUN"+"\' ,")
			
		   /*
			* 'MON' ,'TUE' ,'WED' ,'THU' ,'FRI' ,'SAT' ,'SUN' , '',
			* Deleting last char ","
			*/
			if(weekDays != null && weekDays.length() >0 ) {
				weekDays.deleteCharAt(weekDays.lastIndexOf(","))
				resultQuery.append(" AND trim(to_char(zb.liefer_dat,'DY')) in ( " + weekDays + " )" )
			} */ 
		
		    if (dayEnt.sun )  weekDays.append("1,")  
			if (dayEnt.mon )  weekDays.append("2,")
			if (dayEnt.tue )  weekDays.append("3,")
			if (dayEnt.wed )  weekDays.append("4,")
			if (dayEnt.thu )  weekDays.append("5,")
			if (dayEnt.fri )  weekDays.append("6,")
			if (dayEnt.sat )  weekDays.append("7,")
			
		   /*
			* 'MON' ,'TUE' ,'WED' ,'THU' ,'FRI' ,'SAT' ,'SUN' , '',
			* Deleting last char ","
			*/
			if(weekDays != null && weekDays.length() >0 ) {
				weekDays.deleteCharAt(weekDays.lastIndexOf(","))
				resultQuery.append(" AND to_char(zb.liefer_dat,'D','NLS_DATE_LANGUAGE=AMERICAN') in ( " + weekDays + " )" )
			}  			
			
		} // end of blnReport check
		
	  resultQuery
    }//end of getDelDayOrdParamWhereClause		
	
	/* To get the where clause based on the selected filter values  of the  supplier from for MD tables*/
	def getArtSuppParamWhereClause: StringBuffer = {
		var resultQuery = new StringBuffer()
			
	   /*
		* list of suppNr
		*/
		if(suppNr != null && !suppNr.trim().equals("")) {
			resultQuery.append(" and to_number(lief.LIEF_NR) in (" + UFMUtils.doSplit(suppNr) + ") "  )
		} 
		
	   /*
		* list of suppName
	    */
	    if(suppName != null && !suppName.trim().equals("")) {
		  resultQuery.append(" and upper(li.MATCH_NAME) LIKE \'"+suppName.trim().toUpperCase()+"\' "  )
	    }
	  
	  /**
	   * supplier  fetching query will change based on the country code  ( liallg.lief_art )
	   * for DE need to check liallg.lief_art   !='L' and Other countries need to check liallg.lief_art   !='I'
	   */
	   if ( country!=null && country.trim().equalsIgnoreCase("DE")  ) resultQuery.append(" AND liallg.lief_art   !='L' ") 
	     else resultQuery.append(" AND liallg.lief_art   !='I' ")  
  		 resultQuery
	}//end of getArtSuppParamWhereClause	

    /* To get the where clause based on the selected filter values  of the  supplier for  master tables which are used for sperr state and bubp price*/
	def getSuppWhereClause: StringBuffer = {
		var resultQuery = new StringBuffer()
			
	   /*
		* list of suppNr
		*/
		if(suppNr != null && !suppNr.trim().equals("")) {
			resultQuery.append("  and to_number(ma.LIEF_NR) in (" + UFMUtils.doSplit(suppNr) + ") "  )
		} 
	  resultQuery
    }// end of getSuppWHereClause
	
   /*
	* where clause building for available qty check in filter
    */
	def getAvailableQtyWhereClause: StringBuffer = {
		var resultQuery = new StringBuffer()
		
			if(isRemStockCriteriaExists) {
			resultQuery.append("  AND  DECODE(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) " +  remStkCriteria.trim + " ")  
		}	
   	  resultQuery
	}// end of getAvailableQtyWhereClause
	
	
	/* To know whether the Remaining stock criteria (=0 or >0 or <0 )is selected*/
	def isRemStockCriteriaExists(): Boolean = return (remStkCriteria != null && !(remStkCriteria.trim().equals(""))) 	
	
	/* To set the logged in user id */
    def loggedInUserID = loggedInUsrID
	def loggedInUserID_=(s: String): Unit = {		
		loggedInUsrID = s
	}  
	
	def projetVlXdId = projVlXdId
	def projetVlXdId_=(i: Int): Unit = {		
		projVlXdId = i
	}  
	var HistSaleInfo:JBoolean = false
 }//end of entity class.

@serializable 
case class WeekDays( var mon: JBoolean
				    ,var tue: JBoolean
				    ,var wed: JBoolean
				    ,var thu: JBoolean
				    ,var fri: JBoolean
				    ,var sat: JBoolean
				    ,var sun: JBoolean				    
)
