package net.metrosystems.ufm.generalparameter.entity

import java.lang.{Boolean => JBoolean}

@serializable 
case class OrderReportsEntity(   
  var considerSundayForLeadtimeCorrection: JBoolean,  
  var titlePrintOnLocalAndEnglish: JBoolean,
  var printForeignCorrency : JBoolean,
  var priceOnOrders: JBoolean,  
  var printTotalOrderValue: JBoolean,
  var correctionLeadtimeBBXDOrder : Option[Int],
  var orderCommentField : String,
  var orderCommentFieldForForeign : String,
  var emailLOV : String,
  var editOrderReports: JBoolean) {
	
	/**
   * To decide whether the entity is changed by user or not. 
   */
  def isChanged(dbEntity: OrderReportsEntity) : Boolean = {
  	var result = false  	
  	if( (dbEntity.considerSundayForLeadtimeCorrection.booleanValue    != this.considerSundayForLeadtimeCorrection.booleanValue) 	|| 
  			(dbEntity.titlePrintOnLocalAndEnglish.booleanValue != this.titlePrintOnLocalAndEnglish.booleanValue) ||
  			(dbEntity.printForeignCorrency.booleanValue    != this.printForeignCorrency.booleanValue) ||
  			(dbEntity.priceOnOrders.booleanValue	      != this.priceOnOrders.booleanValue) ||  			
  			(dbEntity.printTotalOrderValue.booleanValue	!= this.printTotalOrderValue.booleanValue) ||
  			(dbEntity.editOrderReports.booleanValue()	  != this.editOrderReports.booleanValue()) ||  			
  			(dbEntity.correctionLeadtimeBBXDOrder	!= this.correctionLeadtimeBBXDOrder) ||  			
  			!(dbEntity.orderCommentField.equals(this.orderCommentField)) || 
            !(dbEntity.orderCommentFieldForForeign.equals(this.orderCommentFieldForForeign)) || 			
  			!(dbEntity.emailLOV.equals(this.emailLOV))) {  		
  		result = true
  	}//end of change check  	
  	result
  }//end of isEntityChanged
}

