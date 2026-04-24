package net.metrosystems.ufm.storequantities.entity

import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ArrayBuffer
import net.metrosystems.base.util.DateUtil.getQueryDate
import net.metrosystems.ufm.common.util.UFMUtils


@serializable 
case class StoreQtyFilterEntity(
									    var puar:           Int = 0,
									    var projektID:      Int = 0,
									    var assrtName:      String,
									    var dcNr: 	        String,      // list of dcNr
									    var suppNr:         String,    // list of suppNr 
									    var suppName:       String,
									    var sgNr:           String,    
									    var artNr:          String,   
									    var subSysNr:       String,    
									    var artDesc:        String,
									    var remStkCriteria: String = null,
									    var ordNr: String,
									    var ordDay: Date =  null,
									    var DelDayFrom: 	Date, //Date string 
									    var DelDayUntil:    Date, //Date string 
									    var dcList: ArrayBuffer[String] =  ArrayBuffer[String] ()  //  DC list
									) 
 {
	
	private var loggedInUsrID = ""
	private var projVlXdId = -1
	
	/* To get the where clause based on the selected filter values */
	def getWhereClause(): StringBuffer  = {

	    var resultQuery = new StringBuffer()
		var weekDays    = new StringBuffer()

	   /*
		* This sub query will execute only when puar is not null
 	    */		
		if( puar !=0 ) {
		
		  resultQuery.append(" AND zb.PROJEKT_VL_XD_ID in ( select zpv.PROJEKT_VL_XD_ID "
							+ " from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp ,zb_eksg_xd ze"
                            + " where  zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID " 
                            + " and zp.status = \'IWO\'"
                            + " and zp.eksg_xd_id = ze.eksg_xd_id "
                            + " and ze.eksg = "+puar
                            + " )"
                          )
		}	    
	    
	    
	   /*
		* This sub query will execute only when projektID is not null
 	    */		
		if( projektID !=0 ) {
		
		  resultQuery.append(" AND zb.PROJEKT_VL_XD_ID in ( select zpv.PROJEKT_VL_XD_ID "
							+ " from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp "
                            + " where  zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID " 
                            + " and zp.status = \'IWO\'"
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
		
		
		if(ordNr != null && !(ordNr.trim().equals(""))) resultQuery.append(" and zlb.bestell_nr in (" + UFMUtils.doSplit(ordNr) + ") ")
		
	   /*
		* Supplier Name Filter
		*/
  	    if(suppName != null && !suppName.trim().equals("")) {
		  resultQuery.append(" and upper(ll.MATCH_NAME) LIKE \'"+suppName.trim().toUpperCase()+"\' "  )
	     }
		
		/*
		 * ordDaye given
		 */
		 if(ordDay != null ) {
		    resultQuery.append(" AND zb.bestell_dat = \'" + getQueryDate(ordDay) + "\'" )
		 } 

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
			//  resultQuery.append(" AND zb.liefer_dat = \'" + getQueryDate(getNextDayDate()) + "\'" )
		 }
		 
	resultQuery
   }//end of getWhereClause		
	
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
  	
 }//end of entity class.

