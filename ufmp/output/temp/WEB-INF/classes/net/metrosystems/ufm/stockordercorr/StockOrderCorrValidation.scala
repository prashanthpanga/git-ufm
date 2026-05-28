package net.metrosystems.ufm.stockordercorr

import scala.annotation.serializable

import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.stockordercorr.entity.StkOrdCorrSelectedFilterEntity



@serializable
class StockOrderCorrValidation(parent: StockOrderCorrScreen) {
  
    /**
   * To check whether the given PUAR is valid or not  
   */
   def isValidPuarCriteria(sosEntity: StkOrdCorrSelectedFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if ((sosEntity.puar == 0 || sosEntity.puar.toString().trim().equals(""))){
      sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    } else sb = null
    sb
  } //end of isValidPuarCriteria

  
  /**
	 * To check whether the given additional filter criteria is valid or not  
	 */
	def isValidAdlCriteriaString (criteria: String): StringBuffer = {
		var sb = new StringBuffer(parent.getKeyVal("socAdditialCriteriaIsNotValid"))		
		
		val wordsArray = criteria.split("[ ,;]+")    
    for (word <- wordsArray) try { word.toInt } catch {
      case e: Throwable => {
        sb
      }
    }
		sb.delete(0, sb.length()) 
	}//end of isValidAdlFilterString
	
	/**
	 * To check whether the given additional filter criteria is valid or not  
	 * for 
	 */
	def isValidAdlFilterCriteria (sosEntity: StkOrdCorrSelectedFilterEntity): StringBuffer = {
		var sb = new StringBuffer()		
		
		if(sosEntity.ordNr != null && !(sosEntity.ordNr.trim().equals(""))) {
			var sb = isValidAdlCriteriaString(sosEntity.ordNr)
			if(sb.length() > 0)
			  sb
		}

		if(sosEntity.sgNr != null && !(sosEntity.sgNr.trim().equals(""))) {
			var sb = isValidAdlCriteriaString(sosEntity.sgNr)
			if(sb.length() > 0) 
			  sb
		}		
		
		
		if(sosEntity.artNr != null && !(sosEntity.artNr.trim().equals(""))) {
			var sb = isValidAdlCriteriaString(sosEntity.artNr)
			if(sb.length() > 0) 
			  sb
		}
		
		if(sosEntity.subSysNr != null && !(sosEntity.subSysNr.trim().equals(""))) {
			var sb = isValidAdlCriteriaString(sosEntity.subSysNr)
			if(sb.length() > 0) 
			  sb
		}

		if(sosEntity.suppNr != null && !(sosEntity.suppNr.trim().equals(""))) {
			var sb = isValidAdlCriteriaString(sosEntity.suppNr)
			if(sb.length() > 0) 
			  sb
		}		
		
		sb 
	}//end of isValidAdlFilterCriteria  
  
 	/**
	 * To check whether the given additional filter criteria is valid or not  
	 * for 
	 */
	def isAdlFilterCriteriaExists (sosEntity: StkOrdCorrSelectedFilterEntity): Boolean = {
		var isExists = false				
		if(sosEntity.ordNr != null && !(sosEntity.ordNr.trim().equals(""))) isExists = true		
		if(sosEntity.sgNr != null && !(sosEntity.sgNr.trim().equals(""))) isExists = true		
		if(sosEntity.artNr != null && !(sosEntity.artNr.trim().equals(""))) isExists = true			
		if(sosEntity.subSysNr != null && !(sosEntity.subSysNr.trim().equals(""))) isExists = true
		if(sosEntity.artDesc != null && !(sosEntity.artDesc.trim().equals(""))) isExists = true
		if(sosEntity.remStkCriteria != null && !(sosEntity.remStkCriteria.trim().equals(""))) isExists = true
		
		/*Additional Filter check for Supplier number and Supplier name */
		if(sosEntity.suppNr != null && !(sosEntity.suppNr.trim().equals(""))) isExists = true
		if(sosEntity.suppName != null && !(sosEntity.suppName.trim().equals(""))) isExists = true
		
		isExists 
	}//end of isValidCorrLeadtimeBBXDOrder
	

	

	/**
	 * To check whether the given additional filter criteria is valid or not  
	 * for 
	 */
	def isValidSuppCriteria (sosEntity: StkOrdCorrSelectedFilterEntity): StringBuffer = {
  	   var sb = new StringBuffer()	  
	  		
		if(sosEntity.suppName != null && !(sosEntity.suppName.trim().equals(""))) {
		    val result = sosEntity.suppName.replace("%","").trim()
			if(result.length() < 3) {
			  sb.append(parent.getKeyVal("suppNameCheck"))
              sb
			}
		}
		
		
		sb 
	}//end of isValidSuppCriteria  	
	
	

	
	/**
	 * To check whether the given Order Day  filter criteria is valid or not  
	 * for 
	 */
	def isValidOrdDay (sosEntity: StkOrdCorrSelectedFilterEntity): StringBuffer = {
  	   var sb = new StringBuffer()	  
  	   val dateFormat = DateUtil.dateFormat
  	   
  	   		if(sosEntity.ordDay != null &&    sosEntity.DelDayFrom != null      ) { 
		  
				if(  ( sosEntity.ordDay.after( sosEntity.DelDayFrom )) && !(DateUtil.isSameDay(sosEntity.DelDayFrom,sosEntity.ordDay))) {
						sb.append(parent.getKeyVal("ordDayRangeValidityCheck"))
						sb
				}
		    }else if(sosEntity.ordDay != null &&  sosEntity.DelDayUntil != null      ) { 
				if(  ( sosEntity.ordDay.after( sosEntity.DelDayUntil )) && !(DateUtil.isSameDay(sosEntity.DelDayUntil,sosEntity.ordDay))) {
						sb.append(parent.getKeyVal("ordDayRangeValidityCheck"))
						sb
				}
 		   }
		sb 
	}//end of isValidOrdDay  		
		
	
		
	
}//end of  StockOrderCorrValidation class