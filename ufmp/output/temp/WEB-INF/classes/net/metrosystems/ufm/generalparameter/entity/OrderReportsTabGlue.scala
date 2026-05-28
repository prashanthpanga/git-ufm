package net.metrosystems.ufm.generalparameter.entity

import java.sql.{ResultSet, SQLException, Types}
import scala.annotation.serializable
import scala.collection.mutable.HashMap
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import java.sql.PreparedStatement

@serializable
class OrderReportsTabGlue extends DBGlue[OrderReportsEntity] {
	def defaultMapping = (rs: ResultSet) => new OrderReportsEntity (
												rs.getBoolean("considerSundayForLeadtimeCorrection"), rs.getBoolean("titlePrintOnLocalAndEnglish"),
												rs.getBoolean("printForeignCorrency"), rs.getBoolean("priceOnOrders"), rs.getBoolean("printTotalOrderValue"),
											  if(rs.getObject("correctionLeadtimeBBXDOrder") != null) Some(rs.getInt("correctionLeadtimeBBXDOrder")) else None, rs.getString("orderCommentField"), 
                        rs.getString("orderCommentFieldForForeign"),
											  rs.getString("emailLOV"), false )
	/**
	 * To load the existing SteeringParameters.
	 */
	def loadOrderReportsParam(): OrderReportsEntity = {
		val con = RootApp.datasource.getConnection()
    var stmnt: PreparedStatement = null
    var rs: ResultSet = null
		var stpEntity = new OrderReportsEntity(false, false, false, false, false, Some(-1), "","", "", false)
				
		try {
		  stmnt = con.prepareStatement("select NAME, N_VALUE, C_VALUE, L_VALUE  from c02_parameters where name in ('CONSIDER_SUNDAY_LEADTIME_CORR', 'PRINT_HEADER_IN_LOCAL_AND_ENG', 'PRINT_FOREIGN_CURRENCY', 'PRICE_ON_ORDERS', 'PRINT_TOTAL_AMOUNT', 'CORRECTION_LEADTIME_BBXD', 'ORDER_COMMENT_FIELD', 'ORDER_COMMENT_FIELD_ENG','EMAIL_LOV_FIELD')")
			 rs = stmnt.executeQuery()
			val param = new HashMap[String, Any]
		  
			while (rs.next()) {
				val name = rs.getString("NAME")			
				val nVal = rs.getInt("N_VALUE")
				val cVal = rs.getString("C_VALUE")
				val lVal = rs.getString("L_VALUE")	
				matchName(name, nVal, cVal, lVal, stpEntity)
			}//end of while
		} catch {
			case sqlE:SQLException => {
				log.error("Load OrderReportParams failed:" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
				log.error("Load OrderReportParams failed:" ,e)
				throw e
			}
		} finally {
      if(stmnt != null) stmnt.close()
      if(rs != null) rs.close()
			if (con != null) con.close()
		}//end of try
		
		stpEntity				
	}//end of loadOrderReportsParam
	
	def save(entity: OrderReportsEntity) = {}
	
	/**
	 * To save the given SteeringParam to the DB
	 */
	def saveORs(entity: OrderReportsEntity): Boolean = {		
		val con = RootApp.datasource.getConnection()
		var isSaveSuccess = false
		
		try {			
			var updateStmt = "update c02_parameters set N_VALUE = ?, C_VALUE = ? where name = ? "
			val updStatementForOrdComment = "update c02_parameters set N_VALUE = ?, L_VALUE = ? where name = ? "
			val pstmtForOrdComment = con.prepareStatement(updStatementForOrdComment)
			val pstmt  = con.prepareStatement(updateStmt)
			var noOfUpdatedRec = 0
			
			if(entity.considerSundayForLeadtimeCorrection) {					
				pstmt.setInt(1, 1)				
				pstmt.setNull(2, Types.VARCHAR)				
				pstmt.setString(3, "CONSIDER_SUNDAY_LEADTIME_CORR")								
			} else {				
				pstmt.setInt(1, 0)
				pstmt.setNull(2, Types.VARCHAR)
				pstmt.setString(3, "CONSIDER_SUNDAY_LEADTIME_CORR")
			}			
			noOfUpdatedRec = pstmt.executeUpdate()			
			
			if(entity.titlePrintOnLocalAndEnglish) {											
				pstmt.setInt(1, 1)
				pstmt.setNull(2, Types.VARCHAR)
				pstmt.setString(3, "PRINT_HEADER_IN_LOCAL_AND_ENG")								
			} else {
				pstmt.setInt(1, 0)
				pstmt.setNull(2, Types.VARCHAR)
				pstmt.setString(3, "PRINT_HEADER_IN_LOCAL_AND_ENG")
			}			
			noOfUpdatedRec = pstmt.executeUpdate()
					
			if(entity.printForeignCorrency) {					
				pstmt.setInt(1, 1)
				pstmt.setNull(2, Types.VARCHAR)
				pstmt.setString(3, "PRINT_FOREIGN_CURRENCY")								
			} else {				
				pstmt.setInt(1, 0)
				pstmt.setNull(2, Types.VARCHAR)
				pstmt.setString(3, "PRINT_FOREIGN_CURRENCY")
			}			
			noOfUpdatedRec = pstmt.executeUpdate()						
			
			if(entity.priceOnOrders) {											
				pstmt.setInt(1, 1)
				pstmt.setNull(2, Types.VARCHAR)
				pstmt.setString(3, "PRICE_ON_ORDERS")								
			} else {
				pstmt.setInt(1, 0)
				pstmt.setNull(2, Types.VARCHAR)
				pstmt.setString(3, "PRICE_ON_ORDERS")
			}			
			noOfUpdatedRec = pstmt.executeUpdate()			
			
			if(entity.printTotalOrderValue) {					
				pstmt.setInt(1, 1)
				pstmt.setNull(2, Types.VARCHAR)
				pstmt.setString(3, "PRINT_TOTAL_AMOUNT")								
			} else {				
				pstmt.setInt(1, 0)
				pstmt.setNull(2, Types.VARCHAR)
				pstmt.setString(3, "PRINT_TOTAL_AMOUNT")
			}			
			noOfUpdatedRec = pstmt.executeUpdate()			
			
			if(entity.correctionLeadtimeBBXDOrder != None) {											
				pstmt.setInt(1, entity.correctionLeadtimeBBXDOrder.get)
				pstmt.setNull(2, Types.VARCHAR)
				pstmt.setString(3, "CORRECTION_LEADTIME_BBXD")								
			} else {
				pstmt.setInt(1, 0)
				pstmt.setNull(2, Types.VARCHAR)
				pstmt.setString(3, "CORRECTION_LEADTIME_BBXD")
			}			
			noOfUpdatedRec = pstmt.executeUpdate()					
				
			pstmtForOrdComment.setNull(1, Types.INTEGER)
			pstmtForOrdComment.setString(2, entity.orderCommentField)
			pstmtForOrdComment.setString(3, "ORDER_COMMENT_FIELD")	
			noOfUpdatedRec = pstmtForOrdComment.executeUpdate()
      
      pstmtForOrdComment.setNull(1, Types.INTEGER)
      pstmtForOrdComment.setString(2, entity.orderCommentFieldForForeign)
      pstmtForOrdComment.setString(3, "ORDER_COMMENT_FIELD_ENG") 
      noOfUpdatedRec = pstmtForOrdComment.executeUpdate()
			  
												
			pstmt.setNull(1, Types.INTEGER)
			pstmt.setString(2, entity.emailLOV)
			pstmt.setString(3, "EMAIL_LOV_FIELD")												
			noOfUpdatedRec = pstmt.executeUpdate()  			
			
			
			isSaveSuccess = true
		} catch {
			case sqlE:SQLException => {
				log.error("Save OrderReport params failed:" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
				log.error("Save OrderReport params failed:" ,e)
				throw e
			}
		} finally {
			log.info("Save OrderReportsEntity to c02_parameters table status:" + isSaveSuccess)
			if (con != null) con.close()
		}//end of try
		
		isSaveSuccess
	}//end of save
	
	def loadAll() = List(loadOrderReportsParam)
	def save() = {}
	def load(id: Int) = loadOrderReportsParam	
	def update(entity: OrderReportsEntity) = {}
	
	/**
	 * To load the entity object based on the given name.
	 */
	def matchName(name: String, nValue: Integer, cValue: String, lValue: String, entiry: OrderReportsEntity): Any = name match {
    case "CONSIDER_SUNDAY_LEADTIME_CORR" => {     	
    	if (nValue != null && nValue.intValue() == 1) {
    		entiry.considerSundayForLeadtimeCorrection = true    		
    	} else {
    		entiry.considerSundayForLeadtimeCorrection = false
    	}
    }
    case "PRINT_HEADER_IN_LOCAL_AND_ENG" => { 
    	if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
    		entiry.titlePrintOnLocalAndEnglish = true    		
    	} else {
    		entiry.titlePrintOnLocalAndEnglish = false
    	}
    }
    case "PRINT_FOREIGN_CURRENCY" => { 
    	if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
    		entiry.printForeignCorrency = true    		
    	} else {
    		entiry.printForeignCorrency = false
    	}
    }    
    case "PRICE_ON_ORDERS" => { 
    	if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
    		entiry.priceOnOrders = true    		
    	} else {
    		entiry.priceOnOrders = false
    	}
    }
    case "PRINT_TOTAL_AMOUNT" => { 
    	if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
    		entiry.printTotalOrderValue = true    		
    	} else {
    		entiry.printTotalOrderValue = false
    	}
    }
    case "CORRECTION_LEADTIME_BBXD" => { 
    	if (nValue != null) {
    		entiry.correctionLeadtimeBBXDOrder = Some(nValue)    		
    	} else {
    		entiry.correctionLeadtimeBBXDOrder = Some(-1)
    	}
    }
    	
    case "ORDER_COMMENT_FIELD" => entiry.orderCommentField = if(lValue == null) "" else lValue
    
    case "ORDER_COMMENT_FIELD_ENG" => entiry.orderCommentFieldForForeign = if(lValue == null) "" else lValue 
    	    
    case "EMAIL_LOV_FIELD" =>	entiry.emailLOV = if(cValue == null) "" else cValue    
  }//end of matchName
	
/********** case class for reference ********	 
	case class OrderReportsEntity(   
	  var considerSundayForLeadtimeCorrection: JBoolean,  
	  var titlePrintOnLocalAndEnglish: JBoolean,
	  var printForeignCorrency : JBoolean,
	  var priceOnOrders: JBoolean,  
	  var printTotalOrderValue: JBoolean,
	  var correctionLeadtimeBBXDOrder : scala.Integer,
	  var orderCommentField : String,
	  var emailLOV : String,
	  var editOrderReports: JBoolean) {
	}

  ************** respective DB entry fields************+
  
	CONSIDER_SUNDAY_LEADTIME_CORR
	PRINT_HEADER_IN_LOCAL_AND_ENG
	PRINT_FOREIGN_CURRENCY
	PRICE_ON_ORDERS
	PRINT_TOTAL_AMOUNT
	CORRECTION_LEADTIME_BBXD
	ORDER_COMMENT_FIELD
	EMAIL_LOV_FIELD		
********* case class for reference ********/
}//end of SteeringParamTabGlue

