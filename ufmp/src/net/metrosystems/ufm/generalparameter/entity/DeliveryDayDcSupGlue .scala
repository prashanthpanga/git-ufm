package net.metrosystems.ufm.generalparameter.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.StateChangeType
import java.sql.Connection
import java.sql.PreparedStatement
import java.util.Date
import net.metrosystems.base.util.DateUtil
import java.sql.SQLException

@serializable
class DeliveryDayDcSupGlue extends DBGlue[DeliveryDayDCSupEntity] {
  
 def defaultMapping = (rs: ResultSet) => {
  val entity =  DeliveryDayDCSupEntity(Some(rs.getInt("ORD_DC")),
                      Some(rs.getString("ORD_DC_NAME")),
                      Some(rs.getInt("DEL_DC")),
                      Some(rs.getString("DEL_DC_NAME")),
                      Some(rs.getInt("COMM_SUPP")),
                      Some(rs.getString("COMM_SUPP_NAME")))
                                          
   entity
  }
  def load(id: Int) = loadAll.head
  
   /**
   * To load all DeldayDcSup list
   */
  def loadAll() = {
   
    try {
        var result = _load("SELECT OD.ORD_DC, OD.ORD_DC_NAME, OD.DEL_DC, OD.DEL_DC_NAME, OD.COMM_SUPP, OD.COMM_SUPP_NAME FROM ZB_ORDER_DELIVERY_DC_SUPP OD", Nil)
      result = result.sortWith((a, b) => (a.ordDcNumber < b.ordDcNumber))

      result
    } catch {
      case sqlE: Exception => {
        log.error("Load all delDayDCsupplier list  is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Load all delDayDCsupplier list  is failed:" ,e)
        throw e
      } 
    }
  } //end of loadAll
  
  
   /**
   * To Add/Delete the given list of VTO supplier given state change type 
   */ 
  def doSync(dcList: ListBuffer[DeliveryDayDCSupEntity], userId: String):StringBuffer = {
    var sb = new StringBuffer
    val con = RootApp.datasource.getConnection() 
    try {
         
      for(dcLi <- dcList) {     
        val changeType:StateChangeType.Value = dcLi.getChangeType      
        
        /* do sync parent/puar entity */ 
        changeType match {
          case StateChangeType.DELETE => { deleteDC(dcLi,userId,con) }       
          case StateChangeType.UPDATE => { /*No update method*/ }        
          case StateChangeType.ADD => { saveDelDayRecord(dcLi,userId,con) }       
          case _ => {
            log.debug("Nothing to do any sync operation with this change type:" + changeType)
          }
        }//end of match case                 
      }//end of parent loop   
    } catch {     
      case e:Exception => {
        log.error("Data sync operation for orderDeliverDayDcSupplier is failed:" ,e)
        throw e
      }
    } finally {     
      if (con != null) con.close()
    }//end of try
        
    sb
  }//end of doSave
  
  
   def saveDelDayRecord(enty: DeliveryDayDCSupEntity,userId:String, con: Connection): (Int) = {
    log.debug(" insertStore() called... ")
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      //inserting Delivery day supplier Record
      pstmt = con.prepareStatement("INSERT INTO ZB_ORDER_DELIVERY_DC_SUPP (ORD_DC, ORD_DC_NAME, DEL_DC, DEL_DC_NAME, COMM_SUPP, COMM_SUPP_NAME,ERST_PERS_NR,ERST_DAT,AEND_PERS_NR,LETZ_AEND_DAT) VALUES (?,?,?,?,?,?,?,?,?,?)")
      pstmt.setLong(1, enty.ordDcNumber) 
      pstmt.setString(2, enty.ordDcName)
      pstmt.setLong(3, enty.delDayDcNum)
      pstmt.setString(4, enty.delDayDcName)
      pstmt.setLong(5, enty.comSuppNum)
      pstmt.setString(6, enty.comSuppName)
      pstmt.setString(7, userId) //created person
      pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
      pstmt.setString(9, userId) //modified user
      pstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date

      /** To execute the query to insert a record*/
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("inserting deliveryDay record  is failed ", sqlE)
        log.error(sqlE.getMessage(), sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("inserting deliveryDay record  is failed  ", e)
        log.error(e.getMessage(), e)
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    (result)
  } //end of insertStore
  
  
   /**
   * To delete the dc using the given ordDc,DelDayDc and Supplier number combination
   */
  def deleteDC(dcLi: DeliveryDayDCSupEntity,userId:String,con:Connection): Boolean = {
    var isDeleted: Boolean = false
    try {
      val stmnt = con.prepareStatement("DELETE FROM ZB_ORDER_DELIVERY_DC_SUPP OD WHERE 1 = 1 AND OD.ORD_DC = ? AND OD.DEL_DC = ? AND OD.COMM_SUPP = ? " )
      stmnt.setLong(1, dcLi.ordDcNumber)
      stmnt.setLong(2, dcLi.delDayDcNum)
      stmnt.setLong(3, dcLi.comSuppNum)
      stmnt.executeUpdate()     
      isDeleted = true
    } catch {
      case sqlE: Exception => {
        log.error("Delete from ZB_ORDER_DELIVERY_DC_SUPP where 1=1  and  LIEF_NR = " + dcLi.ordDcNumber) 
        log.error("Delete orderDayDc is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Delete from ZB_ORDER_DELIVERY_DC_SUPP where 1=1 and     LIEF_NR = " + dcLi.ordDcNumber)
        log.error("Delete orderDayDc is failed:" ,e)
        throw e
      }     
    } finally {
    }//end of try//end of try
    
    isDeleted       
  }//end of deleted OrderDay Dc
  
  def getSupplierSearch(suppNo:Int):String = {
      val con = RootApp.datasource.getConnection() 
      var pStmt: PreparedStatement = null
      var rs: ResultSet = null
      var supplierName = ""
    try { 
       pStmt = con.prepareStatement("select supp.LIEF_NR, supp.MATCH_NAME from LI_LIEFERANT supp  where 1=1 AND supp.LIEF_NR = ?" )
      pStmt.setInt(1, suppNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
       supplierName = rs.getString("MATCH_NAME")
      } //end of while     
    } catch {
      case sqlE: Exception => {
        log.error("Searching  Supplier Name  is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Searching  Supplier Name is failed:" ,e)
        throw e
      }
    }
  supplierName
  }
  
   // check for the logistic supplier.Logistic supplier not allowed as a commercial supplier 
  def delDayRecordExits(addDcRecord: DeliveryDayDCSupEntity): Boolean = {
    var isExist = false   
    var query: String = ""  
      
    try {     
      log.info(" Checking that Record already Exists or not for combination of  - > Order Dc Number :" + addDcRecord.ordDcNumber + " amd Deliveryday DC:" + addDcRecord.delDayDcNum +"and supplier Number :" +addDcRecord.comSuppNum)        
      if(addDcRecord.ordDcNumber != 0  && addDcRecord.comSuppNum != 0) {
        query = "SELECT OD.ORD_DC, OD.ORD_DC_NAME, OD.DEL_DC, OD.DEL_DC_NAME, OD.COMM_SUPP, OD.COMM_SUPP_NAME FROM ZB_ORDER_DELIVERY_DC_SUPP OD where 1=1 AND  OD.ORD_DC =?  AND  OD.COMM_SUPP = ? "
        if(_load(query, List(addDcRecord.ordDcNumber,addDcRecord.comSuppNum )).size > 0) isExist = true
      
      } else {
        log.error("Not a valid parameters to validate the orderDeliveryDcsupplier comb")
      }
    } catch {
      case sqlE: Exception => {
        log.error("Validation of adding Order Dc and supplier is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Validation of adding Order Dc and supplier is failed:" ,e)
        throw e
      } 
    } finally {
      log.info(" Sataus of adding  Order Dc and supplier validation:" + isExist )
    }//end of try
    
    isExist 
  }//end of load
  
  
   // check for supplier number and supplier number in LI_LIEFERANT table 
  def supplierRecordExits(suppNo:Int , suppName : String): Boolean = {
    var isExist = false   
    val con = RootApp.datasource.getConnection() 
    var pStmt: PreparedStatement = null
      var rs: ResultSet = null
    try {     
      log.info(" Checking that Record already Exists or not for combination of  - > supplier Number  :" + suppNo + " and supplier Name:" + suppName )        
      if(suppNo != 0  && !suppName.isEmpty()) {
      pStmt = con.prepareStatement(" select l.lief_nr, l.match_name from li_lieferant l where 1=1 and l.lief_nr = ? and l.match_name = ?" )
      pStmt.setInt(1, suppNo)
      pStmt.setString(2, suppName)
      rs = pStmt.executeQuery()
      while (rs.next()) {
       isExist= true 
      } //end of
      } else {
        log.error("Not a valid parameters to validate the orderDeliveryDcsupplier comb")
      }
    } catch {
      case sqlE: Exception => {
        log.error("Validation of adding  supplier is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Validation of adding  supplier is failed:" ,e)
        throw e
      } 
    } finally {
      log.info(" Sataus of adding   supplier validation:" + isExist )
    }//end of try
    
    isExist 
  }//end of load
  
 
  
  
  
  
}
