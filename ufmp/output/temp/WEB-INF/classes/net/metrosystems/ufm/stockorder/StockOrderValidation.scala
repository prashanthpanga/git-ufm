package net.metrosystems.ufm.stockorder

import scala.annotation.serializable

import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.stockorder.entity.StkOrdSelectedFilterEntity


@serializable
class StockOrderValidation(parent: StockOrderScreen) {
    
  /**
   * To check whether the given PUAR is valid or not  
   */
   def isValidPuarCriteria(sosEntity: StkOrdSelectedFilterEntity): StringBuffer = {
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
		var sb = new StringBuffer(parent.getKeyVal("additialCriteriaIsNotValid"))		
		val wordsArray = criteria.split("[ ,;]+")    
    for (word <- wordsArray) try { word.toInt } catch {
      case e: Throwable =>
        {
          sb
        }
    }
		sb.delete(0, sb.length()) 
	}//end of isValidAdlFilterString
	
  
  
	/**
	 * To check whether the given additional filter criteria is valid or not  
	 * for 
	 */
	def isValidAdlFilterCriteria (sosEntity: StkOrdSelectedFilterEntity): StringBuffer = {
		var sb = new StringBuffer()		
		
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
	def isAdlFilterCriteriaExists (sosEntity: StkOrdSelectedFilterEntity): Boolean = {
		var isExists = false				
		if(sosEntity.sgNr != null && !(sosEntity.sgNr.trim().equals(""))) isExists = true		
		if(sosEntity.artNr != null && !(sosEntity.artNr.trim().equals(""))) isExists = true			
		if(sosEntity.subSysNr != null && !(sosEntity.subSysNr.trim().equals(""))) isExists = true
		if(sosEntity.artDesc != null && !(sosEntity.artDesc.trim().equals(""))) isExists = true
   	    if(sosEntity.merGroupId != null && !(sosEntity.merGroupId.trim().equals(""))) isExists = true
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
	def isValidSuppCriteria (sosEntity: StkOrdSelectedFilterEntity): StringBuffer = {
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
	 * To check whether the given  DelDayFrom filter criteria is valid or not  
	 * for 
	 */
	def isValidDelDayFrom (sosEntity: StkOrdSelectedFilterEntity): StringBuffer = {
  	   var sb = new StringBuffer()	  
	  		
  	  if(sosEntity.DelDayFrom == null ) {
      sb.append(parent.getKeyVal("delDayFromMandatoryCheck"))
      sb

  	  }else	 if(sosEntity.DelDayFrom != null ) {
  		  val dateFormat = DateUtil.dateFormat
	  
  		  if(  ( sosEntity.DelDayFrom.before( DateUtil.getDate (dateFormat.format(DateUtil.getCurrentDate()))))
	      
        && !(DateUtil.isSameDay(sosEntity.DelDayFrom, DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))))) {
        sb.append(parent.getKeyVal("delDayFromValidityCheck"))
        sb
				}
			}
		sb 
	}//end of isValidSuppCriteria  	
	

	/**
	 * To check whether the given DelDayUntil filter criteria is valid or not  
	 * for 
	 */
	def isValidDelDayUntil (sosEntity: StkOrdSelectedFilterEntity): StringBuffer = {
  	   var sb = new StringBuffer()	  
  	   val dateFormat = DateUtil.dateFormat
  	   
		if(sosEntity.DelDayFrom == null &&  sosEntity.DelDayUntil != null ) {
			if(  ( sosEntity.DelDayUntil.before( DateUtil.getDate (dateFormat.format(DateUtil.getCurrentDate()))))
			    
			 && !(DateUtil.isSameDay(sosEntity.DelDayUntil,DateUtil.getDate (dateFormat.format(DateUtil.getCurrentDate()) )))
			) {
			   sb.append(parent.getKeyVal("delDayUntilValidityCheck"))
			   sb
			}
		}else if(sosEntity.DelDayUntil != null &&  sosEntity.DelDayFrom != null) { 
		  
			if(  ( sosEntity.DelDayFrom.after( sosEntity.DelDayUntil ))
			     && !(DateUtil.isSameDay(sosEntity.DelDayUntil,sosEntity.DelDayFrom))
			
			) {
			   sb.append(parent.getKeyVal("delDayRangeValidityCheck"))
			   sb
			}
		}
		sb 
	}//end of isValidSuppCriteria  		
  		
}//end class