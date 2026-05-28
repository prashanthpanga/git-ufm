package net.metrosystems.ufm.storequantities

import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.storequantities.entity.StoreQtySelectedFilterEntity
import java.util.Date
import java.text.SimpleDateFormat
import net.metrosystems.base.util.UFMLogger.log




@serializable
class StoreQtyValidation(parent: StoreQtyScreen) {
  
    /**
   * To check whether the given PUAR is valid or not  
   */
   def isValidPuarCriteria(fltrEnty: StoreQtySelectedFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if ((fltrEnty.puar == null || fltrEnty.puar.trim().equals(""))){
      sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    } else sb = null
    sb
  } //end of isValidPuarCriteria

  
  /**
	 * To check whether the given additional filter criteria is valid or not  
	 */
	def isValidAdlCriteriaString (criteria: String): StringBuffer = {
		var sb = new StringBuffer(parent.getKeyVal("sqAdditialCriteriaIsNotValid"))		
			
		val wordsArray = criteria.split("[ ,;]+")    
		for(word <- wordsArray)  try { word.toInt} catch { case e: Throwable => { return sb } }		
		sb.delete(0, sb.length()) 
	}//end of isValidAdlFilterString
	
    def isValidFilterSaveName(fltrEnty: StoreQtySelectedFilterEntity): StringBuffer = {
		var sb: StringBuffer = null
		if (fltrEnty.savedFilter == null || fltrEnty.savedFilter.toString().trim().equals("") || fltrEnty.savedFilter.length() > 40)
			sb = new StringBuffer(parent.getKeyVal("savedFilterRequried"))
	   sb
		}
  
	/**
	 * To check whether the given additional filter criteria is valid or not  
	 * for 
	 */
	def isValidAdlFilterCriteria (sosEntity: StoreQtySelectedFilterEntity): StringBuffer = {
		var sb = new StringBuffer()		
		
		
		if(sosEntity.sgNr != null && !(sosEntity.sgNr.trim().equals(""))) {
			var sb = isValidAdlCriteriaString(sosEntity.sgNr)
			if(sb.length() > 0) return sb
		}		
		
		
		if(sosEntity.artNr != null && !(sosEntity.artNr.trim().equals(""))) {
			var sb = isValidAdlCriteriaString(sosEntity.artNr)
			if(sb.length() > 0) return sb
		}
		
		if(sosEntity.subSysNr != null && !(sosEntity.subSysNr.trim().equals(""))) {
			var sb = isValidAdlCriteriaString(sosEntity.subSysNr)
			if(sb.length() > 0) return sb
		}

    
    if(sosEntity.commSupp !=null && !(sosEntity.commSupp.trim().equals(""))){
      var sb = isValidAdlCriteriaString(sosEntity.commSupp)
      if(sb.length() > 0) return sb
    }
/*		if(sosEntity.merGroupId != null && !(sosEntity.merGroupId.trim().equals(""))) {
			var sb = isValidAdlCriteriaString(sosEntity.merGroupId)
			if(sb.length() > 0) return sb
		}	*/	
		
		sb 
	}//end of isValidAdlFilterCriteria  
  
 	/**
	 * To check whether the given additional filter criteria is valid or not  
	 * for 
	 */
	def isAdlFilterCriteriaExists (sosEntity: StoreQtySelectedFilterEntity): Boolean = {
		var isExists = false				
		if(sosEntity.sgNr != null && !(sosEntity.sgNr.trim().equals(""))) isExists = true		
		if(sosEntity.artNr != null && !(sosEntity.artNr.trim().equals(""))) isExists = true			
		if(sosEntity.subSysNr != null && !(sosEntity.subSysNr.trim().equals(""))) isExists = true
		if(sosEntity.artDesc != null && !(sosEntity.artDesc.trim().equals(""))) isExists = true
		if(sosEntity.merGroupId != null && !(sosEntity.merGroupId.trim().equals(""))) isExists = true
		if(sosEntity.flowType != null && !(sosEntity.flowType.trim().equals(""))) isExists = true
		if(sosEntity.commSupp != null && !(sosEntity.commSupp.trim().equals(""))) isExists = true
		if(sosEntity.promo != null && !(sosEntity.promo.trim().equals(""))) isExists = true
		
		isExists 
	}//end of isValidCorrLeadtimeBBXDOrder
	
	
	/**
	 * To check whether the given Order Day  filter criteria is valid or not  
	 * for 
	 */
	def isValidOrdDay (sosEntity: StoreQtySelectedFilterEntity): StringBuffer = {
  	   var sb = new StringBuffer()	  
  	   val dateFormat = DateUtil.dateFormat
  	   	  		
  	  if(sosEntity.ordDay == null || (sosEntity.ordDay.equals(""))) {
	           sb = new StringBuffer(parent.getKeyVal("ordDayMandatoryCheck"))		   
			   return sb

  	  } /*else if(sosEntity.ordDay != null && !(sosEntity.ordDay.equals("")) ) { 
  	   		  if(  ( sosEntity.ordDay.after( DateUtil.getDate (dateFormat.format(DateUtil.getCurrentDate()))))) {
				      sb = new StringBuffer(parent.getKeyVal("storeQtyOrdDayCheck"))
				      return sb
				     
  	   		  }	  
  	   		}*/ 

		sb 
	}//end of isValidOrdDay  
  
	  /** Based on given date and days difference, we calculate the exact date and change day name to the country specific day*/
  	def getweekdayLable(refDate:Date,diff:Int):String={
     var formatedDate = ""
     var weekday = "DD.MM"
     try{
     formatedDate = new SimpleDateFormat("EEE.dd.MM").format(DateUtil.getShiftedDay(refDate,diff))
       weekday =  formatedDate.substring(0, 3) match
           {
           case "Mon" =>
             {
              formatedDate.replaceAll("Mon", parent.getKeyVal("sgMon"))
             }
           case "Tue"=>
             {
               formatedDate.replaceAll("Tue", parent.getKeyVal("sgTue"))
             }
            case "Wed" =>
             {
              formatedDate.replaceAll("Wed", parent.getKeyVal("sgWed"))
              }
           case "Thu"=>
             {
               formatedDate.replaceAll("Thu", parent.getKeyVal("sgThu"))
             }
            case "Fri" =>
             {
               formatedDate.replaceAll("Fri", parent.getKeyVal("sgFri"))
             }
           case "Sat"=>
             {
              formatedDate.replaceAll("Sat", parent.getKeyVal("sgSat"))
              }  
            case "Sun"=>
             {
              formatedDate.replaceAll("Sun", parent.getKeyVal("sgSun"))
             }   
             case _ =>{ log.info(s"un-known weekday found ${formatedDate}");"DD.MM"}
           }
     
     }
     catch{
       case e:Exception => log.error("unable to get weekdayLable for "+formatedDate, e)
       weekday = "DD.MM"
     }
     weekday
   }
 
		
	
		
	
}//end of  StockOrderCorrValidation class