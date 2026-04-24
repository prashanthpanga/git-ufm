package net.metrosystems.ufm.dsd.entity

import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppConstants
import java.math.BigDecimal

@serializable
class DSDOrdInsUpdGlue() extends DBGlue[DSDOrdEntity] {

  def defaultMapping = (rs: ResultSet) => DSDOrdEntity(rs.getInt("artNo"),
    rs.getString("art_bez"),
    rs.getInt("varNo"),
    rs.getInt("gebiNr"),
    rs.getInt("subSys"),
    rs.getInt("moq"),
    rs.getBigDecimal("price"),
    rs.getBigDecimal("ordQty"),
    rs.getInt("projArtId"),
    rs.getLong("ordNo"),
    rs.getString("ordStatus"),
    rs.getInt("ord_tid"),
    false,
    0.0f)

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: DSDOrdEntity) = {}
  def update(entity: DSDOrdEntity) = {}
  def loadAll = _load("", Nil)

  var dsdOrdEntyList: ListBuffer[DSDOrdEntity] = null

  def insertDsdOrdRecords(lbDsdOrds: ListBuffer[DSDOrdEntity], filterEnty: DSDOrdSelFilterEntity, con: Connection): Int = {
    var result = 0
    try {
      /** Get new or existing order no*/
      var dsdOrderEntity = createOrderByOrderParam(filterEnty, con)
      result = insertParentRecords(dsdOrderEntity, con)
      if (result > 0) result = insertChildRecords(lbDsdOrds, dsdOrderEntity, con)
    } catch {
      case sqlE: SQLException => {
        log.error("insertHeaderTabRecord()Insert operation is failed: for Dsd articles: Query:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertHeaderTabRecord()Insert operation is failed: for Dsd articles: Query:", e)
        result = -1
        throw e
      }
    }
    result
  } //end of insertDsdOrdRecords

  val updateDSDOrder4SAQry = """
		  update zb_bestellung  set    lager_lief_nr       = ?
		  							  , aend_pers_nr       = ?
		  							  , status = ?
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ?
		  			and  tid				  = ?
    """

  def updateDSDOrder4SA(filterEnty: DSDOrdSelFilterEntity, con: Connection) = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(updateDSDOrder4SAQry)
    try {
      log.debug(" updateDSDOrder4SA=> " + updateDSDOrder4SAQry)
      pstmt.setInt(1, filterEnty.dcNo)
      pstmt.setString(2, filterEnty.userID) //aend_pers_nr
      pstmt.setString(3, filterEnty.stGroupId)
      pstmt.setLong(4, filterEnty.orderNo.toLong)
      pstmt.setLong(5, filterEnty.tid.toLong)
      pstmt.executeUpdate()
      log.debug(" DSD Order DC Update successfully done .. for ordNr[ " + filterEnty.orderNo + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("updateDSDOrder4SA() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateDSDOrder4SA() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  }

  def updateDsdOrderRecords(lbDsdOrds: ListBuffer[DSDOrdEntity], filterEnty: DSDOrdSelFilterEntity, con: Connection) = {
    var result = 0
    try {
      result = updateDsdPriQtyRecords(lbDsdOrds, filterEnty, con)
    } catch {
      case sqlE: SQLException => {
        log.error("updateDsdOrderRecords()update operation is failed: for Dsd articles: Query:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateDsdOrderRecords()update operation is failed: for Dsd articles: Query:", e)
        result = -1
        throw e
      }
    }
    result
  } //end of updateDsdOrderRecords

  def updateDsdOrderRecords4DSD(lbDsdOrds: ListBuffer[DSDOrdEntity], userId: String, con: Connection) = {
    var result = 0
    try {
      var ordNums=new StringBuffer()
      result = updateDsdPriQtyRecords4DSD(lbDsdOrds, userId, con)
      var ordNosMap=lbDsdOrds.map(_.ordNo).distinct.foreach( ele=>{
        ordNums.append(ele)
        ordNums.append(",")
      })
      ordNums = ordNums.deleteCharAt(ordNums.length() - 1)
      var userEmailAdd=getEmailIDFrmUserIDForDSD(con, userId)  
     var resCheck=updateEmailIdsforDSDOrdNos(ordNums, userEmailAdd, con)
     log.debug(" the no of updated order numbers with email :" + resCheck)   
    } catch {
      case sqlE: SQLException => {
        log.error("updateDsdOrderRecords4DSD()update operation is failed: for Dsd articles: Query:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateDsdOrderRecords4DSD()update operation is failed: for Dsd articles: Query:", e)
        result = -1
        throw e
      }
    }
    result
  } //end of updateDsdOrderRecords4DSD

  def updateEmailIdsforDSDOrdNos(ordNums:StringBuffer,userEmail:String,con:Connection):Int={
    var rsEmailId: java.sql.ResultSet = null
    var pstmt: java.sql.PreparedStatement = null
    var result = 0
    try {
      pstmt = con.prepareStatement(updateEmail(ordNums))
      pstmt.setString(1, userEmail)
      result = pstmt.executeUpdate()
      log.debug(" Email ID updated  given order:\n" + updateEmail(ordNums))
    
    } catch {
      case e: Exception => {
        log.error("Error in Email ID updated  given order" ,e)
      }
    } finally {
      if (rsEmailId != null) rsEmailId.close()
      if (pstmt != null) pstmt.close()
    }
    result
  }
  /**create a new order no if no order in export status*/

  def createOrderByOrderParam(filterEnty: DSDOrdSelFilterEntity, con: Connection): DSDOrdSelFilterEntity = {
    try {
      /**get the last order no */
      val orderNo = findLastOrderNumber(filterEnty, con)
      if (orderNo != 0) {
        /**Export order exist then create new order nr and assign Entity */
        val recordInfo = isExportedDsdOrder(orderNo, con)
        /** if tid not exit then create new tid for export order and not existing order*/
        if (recordInfo._3 == 0) filterEnty.tid_=(getTid(con).toLong) else filterEnty.tid_=(recordInfo._3);
        if (recordInfo._1) {
          /**Get the new order no and status*/
          filterEnty.orderNo_=(getNewOrderNumber(filterEnty, con).toString()); filterEnty.status_=(recordInfo._2)
        } else {
          /**Set the existing order no and status*/
          filterEnty.orderNo_=(orderNo.toString()); filterEnty.status_=(recordInfo._2)
        }
      } else {
        throw new SQLException("In order no creation process occuring exception")
      }
    } catch {
      case sqlE: SQLException => {
        log.error("createOrderByOrderParam() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("createOrderByOrderParam() failed:", e)
        throw e
      }
    }
    filterEnty
  } //end of createOrderByOrderParam

  
  def createOrderByOrderParam4SA(filterEnty: DSDOrdSelFilterEntity, con: Connection): DSDOrdSelFilterEntity = {
    try {
      /**get the last order no */
      val orderNo = getOrdNumIfOrdExisits(filterEnty, con)//findLastOrderNumber(filterEnty, con)
      if (orderNo != 0) {
        /**Export order exist then create new order nr and assign Entity */
        val recordInfo = isExportedDsdOrder(orderNo, con)
        /** if tid not exit then create new tid for export order and not existing order*/
        if (recordInfo._3 == 0) filterEnty.tid_=(getTid(con).toLong) else filterEnty.tid_=(recordInfo._3);
        if (recordInfo._1) {
          /**Get the new order no and status*/
          filterEnty.orderNo_=(getNewOrderNumber(filterEnty, con).toString()); filterEnty.status_=(recordInfo._2)
        } else {
          /**Set the existing order no and status*/
          filterEnty.orderNo_=(orderNo.toString()); filterEnty.status_=(recordInfo._2)
        }
      } else {       
         filterEnty.tid_=(getTid(con).toLong)
         filterEnty.orderNo_=(getNewOrderNumber(filterEnty, con).toString());
         filterEnty.status_=(RootAppConstants.STATUS_IWO)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("createOrderByOrderParam4SA() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("createOrderByOrderParam4SA() failed:", e)
        throw e
      }
    }
    filterEnty
  } //end of createOrderByOrderParam4SA

  
  
  
  /** get New order number */
  def getNewOrderNumber(filterEnty: DSDOrdSelFilterEntity, con: Connection) = {
    var stmt: CallableStatement = null
    var orderNo:Long = 0
    try {
      stmt = con.prepareCall("{? = call ZB020K01.GET_NEW_ORDERNUMBER(trunc(?),?,?,?,?,?,?,?,?)}")
      log.debug(" getNewOrderNumber: procedure  {  call ZB020K01.GET_NEW_ORDERNUMBER(?,?,?,?,?,?,?,?,?)} ")
      stmt.registerOutParameter(1, java.sql.Types.DECIMAL);
      //set Input parameters
      stmt.setDate(2, DateUtil.toSqlDate())
      stmt.setInt(3, filterEnty.vlHierLfd)
      stmt.setInt(4, filterEnty.stHierLfd)
      stmt.setInt(5, filterEnty.puar)
      stmt.setDate(6, DateUtil.toSqlDate(filterEnty.delDay))
      stmt.setInt(7, filterEnty.supNo.toInt)
      stmt.setInt(8, filterEnty.delSplit);
      stmt.setString(9, filterEnty.ordType);
      stmt.setInt(10, filterEnty.dcNo);
      // Execute the procedure call 
      stmt.execute();
      orderNo = stmt.getLong(1);
    } catch {
      case sqlE: SQLException => {
        log.error("getNewOrderNumber() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getNewOrderNumber() failed:", e)
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
    orderNo
  } // end of getNewOrderNumber

  /** get find last order number */
  def findLastOrderNumber(filterEnty: DSDOrdSelFilterEntity, con: Connection) = {
    var stmt: CallableStatement = null
    var orderNo :Long= 0
    try {
      stmt = con.prepareCall("{? = call ZB020K01.GET_NEW_ORDERNUMBER(trunc(?),?,?,?,?,?,?,?,?)}")
      log.debug(" getNewOrderNumber: procedure  {  call ZB020K01.GET_NEW_ORDERNUMBER(?,?,?,?,?,?,?,?,?)} ")
      stmt.registerOutParameter(1, java.sql.Types.DECIMAL);
      //set Input parameters
      log.debug("Order date in findLastOrderNumber method" + DateUtil.toSqlDate())
      stmt.setDate(2, DateUtil.toSqlDate())
      stmt.setInt(3, filterEnty.vlHierLfd)
      stmt.setInt(4, filterEnty.stHierLfd)
      stmt.setInt(5, filterEnty.puar)
      stmt.setDate(6, DateUtil.toSqlDate(filterEnty.delDay))
      stmt.setInt(7, filterEnty.supNo.toInt)
      stmt.setInt(8, filterEnty.delSplit);
      stmt.setString(9, filterEnty.ordType);
      stmt.setInt(10, filterEnty.dcNo);
      // Execute the procedure call 
      stmt.execute();
        orderNo = stmt.getLong(1)
    } catch {
      case sqlE: SQLException => {
        log.error("findLastOrderNumber() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("findLastOrderNumber() failed:", e)
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
    orderNo
  } //end of findLastOrderNumber
  
  
  def getOrdNumIfOrdExisits(filterEnty: DSDOrdSelFilterEntity, con: Connection) = {  
    val pStmt = con.prepareStatement(getOrdNumIfOrderExisitsQuery)
    var rs: java.sql.ResultSet = null
    var orderNo :Long= 0
    try {
      log.debug("isExistingDsdOrder:" + getOrdNumIfOrderExisitsQuery)
      /** set the input values */
        //set Input parameters
      log.debug("Order date in getOrdNumIfOrdExisits method" + DateUtil.toSqlDate())
      pStmt.setDate(1, DateUtil.toSqlDate())
      pStmt.setInt(2, filterEnty.vlHierLfd)
      pStmt.setInt(3, filterEnty.stHierLfd)
      pStmt.setInt(4, filterEnty.puarId)
      pStmt.setDate(5, DateUtil.toSqlDate(filterEnty.delDay))
      pStmt.setInt(6, filterEnty.supNo.toInt)
      pStmt.setInt(7, filterEnty.dcNo)      
      rs = pStmt.executeQuery()
      while (rs.next()) {
         orderNo = rs.getLong("ordNum")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdNumIfOrdExisits() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getOrdNumIfOrdExisits() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()      
    } //end of finally
orderNo
  }

  /**Get store hier lfd id by using store number */
  def getTid(con: Connection): Int = {
    val pStmt = con.prepareStatement("SELECT TID_SEQ.NEXTVAL as tid FROM dual")
    var rs: java.sql.ResultSet = null
    var tid = 0
    try {
      log.debug("getTid() : SELECT TID_SEQ.NEXTVAL as tid FROM dual")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        tid = rs.getInt("tid")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getTid()  failed:", sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("getTid()  failed:", e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    tid
  } //end of getTid

  /**Any exported record existed or not */
 def isExportedDsdOrder(orderNo: Long, con: Connection): (Boolean, String, Int) = {
    val pStmt = con.prepareStatement(dsdExportedOrder)
    var rs: java.sql.ResultSet = null
    var status: String = null
    var tid = 0
    try {
      log.debug("isExistingDsdOrder:" + dsdExportedOrder)
      /** set the input values */
       pStmt.setLong(1, orderNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        status = rs.getString("status")
        tid = rs.getInt("tid")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("isExistingDsdOrder()  failed:", sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("isExistingDsdOrder()  failed:", e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
    val isExpStatus = if (status != null && status.equalsIgnoreCase(RootAppConstants.DSD_ORD_EXPORTED)) true else false
    tid = if (status != null && !status.equalsIgnoreCase(RootAppConstants.DSD_ORD_EXPORTED)) tid else { status = (RootAppConstants.DSD_ORD_OPEN); 0 }
    // status = if (status != null && !status.equalsIgnoreCase(RootAppConstants.DSD_ORD_EXPORTED)) status else RootAppConstants.DSD_ORD_OPEN
    //1.Exported record existed or not 2.status of the record 3.tid value
    (isExpStatus, status, tid)
  } //end of isExportedDsdOrder

  def insertParentRecords(filterEnty: DSDOrdSelFilterEntity, con: Connection): Int = {
    var result = 0
    var insertParentQuery: String = ""
    var pstmt: PreparedStatement = null
    try {
      /** Get the required insert query to insert records in zb_t_markt_best_temp_xd */
      insertParentQuery = getInsertParentQuery
      log.debug(" insertParentRecords=> parentTID:" + filterEnty.tid + " order no: " + filterEnty.orderNo + " ")
      pstmt = con.prepareStatement(insertParentQuery)
      log.debug(" parentQuery:" + insertParentQuery)
      pstmt.setLong(1, filterEnty.tid) //tid
     pstmt.setLong(2, filterEnty.orderNo.toLong) //bestell_nr
      pstmt.setString(3, filterEnty.ordType) //bestell_typ
      pstmt.setDate(4, DateUtil.toSqlDate()) //bestell_dat
      pstmt.setDate(5, DateUtil.toSqlDate(filterEnty.delDay)) //liefer_dat 
      pstmt.setInt(6, filterEnty.supNo.toInt) //lief_nr
      pstmt.setString(7, filterEnty.status) //bestell_status
      pstmt.setInt(8, filterEnty.puarId) //eksg_xd_id
      pstmt.setInt(9, filterEnty.stHierLfd) //store hier_lfd
      pstmt.setInt(10, filterEnty.vlHierLfd) //vl hier_lfd
      //pstmt.setString(11, RootAppConstants.Fax_NEW) //fax_status
      /** To set the maintenance fields */
      pstmt.setString(11, filterEnty.userID) //erst_pers_nr
      // pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date())) //erst_dat
      pstmt.setString(12, filterEnty.userID) //aend_pers_nr
      pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date())) //letz_aend_dat
      pstmt.setInt(14, filterEnty.dcNo) //(to differentiate between various dcs for DSD orders) - SA
      pstmt.setString(15, filterEnty.stGroupId)
      pstmt.setLong(16,filterEnty.execId)
      /** To execute the query to update a record*/
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("insertParentRecords(),insertArtOrdRecord  is failed :" + filterEnty.tid, sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertParentRecords(),insertArtOrdRecord is failed :" + filterEnty.tid, e)
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } //end of insertParentRecords

  
  def updateExecId(tid:Long, ordNr:Long,execId:Long,con: Connection):Int={
    
     var result = 0
      var pstmt : PreparedStatement = null
      try{
      pstmt=con.prepareStatement(execIdUpdateQuery)
      pstmt.setLong(1,execId)
      pstmt.setLong(2,tid)
      pstmt.setLong(3,ordNr)
      result=pstmt.executeUpdate() 
      }
     catch {
      case sqlE: SQLException => {
        log.error("insertArticleRecords operation is failed: ",sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertArticleRecords operation is failed: ", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()     
    } //end of try
    result        
  }
  
  def insertChildRecords(lbDsdOrd: ListBuffer[DSDOrdEntity], filterEnty: DSDOrdSelFilterEntity, con: Connection,priceCheck:Boolean = false): Int = {
    var result = 1
    var childParentQuery: String = ""
    var pstmt: PreparedStatement = null
    try {
      /** Get the required insert query to insert records in zb_t_markt_best_temp_xd */
      childParentQuery = getInsertChildQuery
      log.debug(" insertChildRecords => parentTID:" + filterEnty.tid + " order no:" + filterEnty.orderNo + " ")
      pstmt = con.prepareStatement(childParentQuery)
      log.debug(" child Query:" + childParentQuery)
      lbDsdOrd.foreach(eleDsd => {
        pstmt.setLong(1, filterEnty.tid) //tid
         pstmt.setLong(2, filterEnty.orderNo.toLong) //bestell_nr
        pstmt.setString(3, filterEnty.ordType) //bestell_typ
        pstmt.setInt(4, eleDsd.artNr) //article no
        pstmt.setInt(5, eleDsd.varNr) //var no 
        pstmt.setInt(6, eleDsd.gebiNr) //gebi no
        pstmt.setBigDecimal(7, new BigDecimal(eleDsd.ordQty.toString())) //soll menge
        if(priceCheck){
        pstmt.setObject(8, null) //price in Eur
        pstmt.setObject(9, null) //price  
        }
        else{
        pstmt.setBigDecimal(8, new BigDecimal(eleDsd.price.toString())) //price in Eur
        pstmt.setBigDecimal(9, new BigDecimal(eleDsd.price.toString())) //price
        }
        /** To set the maintenance fields */
        pstmt.setString(10, filterEnty.userID) //erst_pers_nr
        //pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date())) //erst_dat
        pstmt.setString(11, filterEnty.userID) //aend_pers_nr
        pstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date())) //letz_aend_dat
        pstmt.setInt(13, eleDsd.projectArtId) //projektartikel_xd_id
        pstmt.setInt(14, eleDsd.subSys) //subsysNr
        /**Insert TID to differentiate the SA DSD order and normal DSD order*/
        pstmt.setString(15, eleDsd.marktBestellArtId)
        pstmt.setFloat(16, eleDsd.mrp) //mrp
        pstmt.setFloat(17, eleDsd.vat) //vat
        pstmt.setInt(18, eleDsd.EK_MWST)
        pstmt.setString(19, eleDsd.hsn)
        pstmt.setFloat(20, eleDsd.cGST)
        pstmt.setFloat(21, eleDsd.sGST)
        pstmt.setFloat(22, eleDsd.iGST)
        pstmt.setFloat(23, eleDsd.cess)
        pstmt.addBatch()
      })
      /** To execute the query to insert the child a records*/
      pstmt.executeBatch()
      result = 0
    } catch {
      case sqlE: SQLException => {
        log.error("insertChildRecords(),insertArtOrdRecord is failed :" + filterEnty.tid, sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertChildRecords(),insertArtOrdRecord is failed :" + filterEnty.tid, e)
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } //end of insertChildRecords
  
  
  def getEmailIDFrmUserIDForDSD(con: Connection,userID:String) = {
    var rsEmailId: java.sql.ResultSet = null
    var pstmt: java.sql.PreparedStatement = null
    var userMailAddress = userID
    try {
      pstmt = con.prepareStatement(getEmailIDFrmUserIDForDSDQry())
      pstmt.setString(1, userID)
      rsEmailId = pstmt.executeQuery()
      log.debug("Get Email ID for given user Query:\n" + getEmailIDFrmUserIDForDSDQry())
      if (rsEmailId != null && rsEmailId.next()) userMailAddress = rsEmailId.getString(1)
    } catch {
      case e: Exception => {
        log.error("Error While Retriving the User Mail Address!" ,e)
      }
    } finally {
      if (rsEmailId != null) rsEmailId.close()
      if (pstmt != null) pstmt.close()
    }
    userMailAddress
  }
def getEmailIDFrmUserIDForDSDQry() = {
    """SELECT email,u.USER_ID FROM C20_PERSONNEL p, C20_USERS u, c20_user_functions a
         WHERE p.PERSONAL_ID = u.PSL_PERSONAL_ID
         AND a.usr_user_id = u.user_id
         AND P.PERSONAL_ID = U.PSL_PERSONAL_ID
         AND A.FTN_ALN_APPLICATION_ID = 'ZB'
       AND TRIM(SUBSTR(u.USER_ID, 1, 11)) = TRIM(?)"""
  }

def updateEmail(ordNos:StringBuffer)={
  """
    update zb_bestellung set kommentar=? where bestell_nr in ("""+ordNos+""") 
    """
}
  def updateDsdPriQtyRecords(lbDsdOrds: ListBuffer[DSDOrdEntity], filterEnty: DSDOrdSelFilterEntity, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(priceQtyUpdQuery)
    try {
      log.debug(" priceUpdQuery=> " + priceQtyUpdQuery)
      lbDsdOrds.foreach(dsdEle => {
        /** updating price in zb_lief_bestellung */
        pstmt.setBigDecimal(1, new BigDecimal(dsdEle.price.toString())) // new price update
        pstmt.setBigDecimal(2, new BigDecimal(dsdEle.price.toString())) // new price update in euros
        pstmt.setBigDecimal(3, new BigDecimal(dsdEle.ordQty.toString())) // new qty update
        /** To set the auditing fields */
        pstmt.setString(4, filterEnty.userID)
        pstmt.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date()))
        /** where Clause  */
        pstmt.setLong(6, dsdEle.ordNo)
        pstmt.setInt(7, dsdEle.projectArtId)
        pstmt.addBatch()
      }) // end of article loop
      pstmt.executeBatch()
      log.debug(" article Price/Qty Update successfully done .. for ordNr[ " + filterEnty.orderNo + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("updateChildDsdPriQtyRecords() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateChildDsdPriQtyRecords() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of updateDsdPriQtyRecords

  def updateDsdPriQtyRecords4DSD(lbDsdOrds: ListBuffer[DSDOrdEntity], userId: String, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(priceQtyUpdQuery4DSD)
    try { 
      log.debug(" priceQtyUpdQuery4DSD=> " + priceQtyUpdQuery4DSD)
      lbDsdOrds.foreach(dsdEle => {
        pstmt.setBigDecimal(1, new BigDecimal(dsdEle.ordQty.toString())) // new qty update
        /** To set the auditing fields */
        pstmt.setString(2, userId)
        pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
        /** where Clause  */
       pstmt.setLong(4, dsdEle.ordNo)
        pstmt.setInt(5, dsdEle.projectArtId)
        pstmt.addBatch()
      }) // end of article loop
      pstmt.executeBatch()

      log.debug(" article Price/Qty Update successfully done .. for  ordNrs "+lbDsdOrds.map(_.ordNo))
    } catch {
      case sqlE: SQLException => {
        log.error("updateDsdPriQtyRecords4DSD() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateDsdPriQtyRecords4DSD() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try

    result
  } //end of updateDsdPriQtyRecords4DSD

  def updateDsdPriQtyRecordsSA(lbDsdOrds: ListBuffer[DSDOrdEntity], filterEnty: DSDOrdSelFilterEntity, con: Connection, isFromUpload: Boolean = false , priceCheck: Boolean = false): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    var pstmt1: PreparedStatement = null
    pstmt = con.prepareStatement(updQuery4QtyPrice)
    try {
      // DSD order update with price
      lbDsdOrds.filter(_.price > 0 && isFromUpload).foreach(dsdEle => {
        /** updating price in zb_lief_bestellung */
        pstmt.setBigDecimal(1, new BigDecimal(dsdEle.ordQty.toString())) // new qty update
        /** To set the auditing fields */
        pstmt.setString(2, filterEnty.userID)
        pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
        /**Insert TID to differentiate the SA DSD order and normal DSD order*/
        pstmt.setString(4, null)
        if(priceCheck){
        pstmt.setObject(5, null)
        pstmt.setObject(6, null)
        }
        else{
        pstmt.setBigDecimal(5, new BigDecimal(dsdEle.price.toString()))
        pstmt.setBigDecimal(6, new BigDecimal(dsdEle.price.toString()))
        }
        /** where Clause  */
       pstmt.setLong(7, dsdEle.ordNo)
        pstmt.setInt(8, dsdEle.projectArtId)
        pstmt.addBatch()
      }) // end of article loop
      pstmt.executeBatch()

      // DSD order update with out price
      pstmt1 = con.prepareStatement(updQuery4Qty)
      lbDsdOrds.filter(_.price == 0 || !isFromUpload).foreach(dsdEle => {
        /** updating price in zb_lief_bestellung */

        pstmt1.setBigDecimal(1, new BigDecimal(dsdEle.ordQty.toString())) // new qty update
        /** To set the auditing fields */
        pstmt1.setString(2, filterEnty.userID)
        pstmt1.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

        /**Insert TID to differentiate the SA DSD order and normal DSD order*/
        pstmt1.setString(4, dsdEle.marktBestellArtId)
        /** where Clause  */
       pstmt1.setLong(5, dsdEle.ordNo)
        pstmt1.setInt(6, dsdEle.projectArtId)
        pstmt1.addBatch()
      }) // end of article loop
      pstmt1.executeBatch()
      log.debug(" article Price/Qty Update successfully done .. for ordNr[ " + filterEnty.orderNo + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("updateDsdPriQtyRecordsSA() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateDsdPriQtyRecordsSA() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (pstmt1 != null) pstmt1.close()
    } //end of try
    result
  } //end of updateDsdPriQtyRecordsSA

  /** TO get valid stores of sales line */

  val storeHierLfdQuery = """   
					     SELECT DISTINCT      
					             bkz.hier_lfd as hier_lfd
					        FROM zb_rt_bkz2_view bkz
					           , rt_vl2  vl
					       WHERE vl.hier_lfd  = ?
					         AND ( TRUNC(sysdate) BETWEEN vl.gueltig_ab  AND vl.gueltig_bis
					              OR vl.gueltig_ab            >= TRUNC(sysdate)
					             )
					         AND vl.vl                      = bkz.vl
     						 AND bkz.bkz					= ?
					         AND NVL(bkz.kz_bkz_art,0)      = 0
					         AND NVL(bkz.kz_schliessung,0)  = 0
					         AND bkz.kz_wws                != 899
					         AND bkz.bkz                   != 555
					         AND (   TRUNC(sysdate) BETWEEN bkz.gueltig_ab AND bkz.gueltig_bis
					              OR bkz.gueltig_ab           >= TRUNC(sysdate)
					             )
					       ORDER BY bkz.hier_lfd 
    
   					"""

  val dsdExportedOrder = """
							select 
    						zb.bestell_status as status,
    						zb.tid            as tid
    
    						from zb_bestellung zb
    
							where  1=1 
    						and   zb.bestell_typ ='DSD'
							and   zb.bestell_nr= ?
      
      					  """

  val dsdEntitiesbyOrdNo = """
							select 
    						zlb.art_nr as artNr ,
    						zlb.var as varNr ,
    						zlb.gebi_nr as gebiNr,
    						zlb.ek_preis as ek_preis,
    						zlb.soll_menge as ordQty 
    
    						from  zb_bestellung zb ,
    							  zb_lief_bestellung zlb
    
							where 1=1
							and zb.tid =zlb.tid
      				        and zb.bestell_status != ?
							and zb.bestell_nr = ? ; 
      
      					  """
  def getInsertParentQuery: String = {
    var parentQuery = """
    					insert into ZB_BESTELLUNG 
    				    (
    					TID
    					,bestell_nr
    					,bestell_typ
    					,bestell_dat
    					,liefer_dat
    					,lief_nr
    					,bestell_status
    					,eksg_xd_id
    					,hier_lfd
    					,hier_lfd_vl
    					,fax_status
    					,erst_pers_nr
    					,erst_dat
    					,aend_pers_nr
    					,letz_aend_dat
    				    ,lager_lief_nr
    					,status
              ,MARKT_BESTELL_XD_ID
    					--,markt_best_lief_xd_id
    					)  
    					values (
		    					?  --TID_seqid
		    				   ,?  --orderno
		                       ,?  --order type'DSD'
		    				   ,trunc(?)  --orderdate
		                       ,?  --deliverydate
		    				   ,?  --supplierno
		    				   ,?  --status'IWO'
		    				   ,?  --puar_xd_id
		    				   ,?  --hierarcynumber
    						   ,?  --sales line no
		    				   ,'OPEN'  --fax status'OPEN'
		    				   ,?  --CreatedPerson
		    				   ,sysdate  --OrderCreationdate
		    				   ,?  --ModifiedPerson
		    				   ,?  --LastModifieddate
    					       ,? --DC No (to differentiate between various dcs for DSD orders) - SA
    						   ,?
                   ,?
		    				   --,?  --markt_best_lief_xd_id_seqid
    				         )
                        """

    parentQuery
  } //end of getInsertParentQuery

  def getInsertChildQuery: String = {
    var childQuery = """
    				insert into zb_lief_bestellung
  						(
  						TID											
  						,bestell_nr
    					,bestell_typ 						
  						,art_nr
    					,var
    					,gebi_nr
    					,soll_menge				
  						,ek_preis_eur
    					,ek_preis						
  						,erst_pers_nr
    					,erst_dat						
  						,aend_pers_nr
    					,letz_aend_dat					
  						,projektartikel_xd_id
    				  ,subsys_art_nr
    				  ,markt_bestell_art_xd_id
              ,mrp 
              ,ststz  
              ,EK_MWST
    					--markt_best_lief_xd_id	
  						--markt_best_lief_art_xd_id
              ,HSN
              ,CGST
              ,SGST
              ,IGST
              ,CESS
  						)
  						values
  							(
  							?	---TID_seqid
  					 		,?	---orderno
  							,?	---'DSD'
  							,?	---articlenumber
  							,?	---varnogebino
    						,?
  							,?	---OrderQuanity
  							,?	---priceineuros
  							,?	---price
  							,?	---CreatedPerson
  							,sysdate ---OrderCreationdate
  							,?	---ModifiedPerson
  							,?	---LastModifieddate
  							,?	---Assortment Article ID
    					  ,?  ---SubsysNr
    					  ,?  --Markt_Bestell_ID(To be removed in redesign of Night Run) - SA
                ,?  ---mrp
                ,?  ---vat
                ,?  ---EK_MWST (vat indicator)
  						--	,?	---markt_best_lief_xd_id_seqid
  						--	,?	---markt_best_lief_art_xd_id_seqid 
                ,?  ---HSN
                ,?  --CGST
                ,?  ---SGST
                ,?  ---IGST
                ,?  ---CESS 						
  					  )
  		"""

    childQuery
  } //end of getInsertChildQuery

  /**
   * update query for the qty in  ZB_BESTELLUNG table based on the given  project article id  and order No
   */
  def priceQtyUpdParentQuery = """ 
	   				update zb_bestellung  set    aend_pers_nr       = ?
		   										,letz_aend_dat      = ?  
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ?
		  			and  tid				  = ?
	   			"""

  /**
   * update query for the price and quantity in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order No
   */
  def priceQtyUpdQuery4DSD = """ 
	   				update zb_lief_bestellung set
    											 soll_menge	     = ?
		   										, aend_pers_nr       = ?
		   										, letz_aend_dat      = ?  
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
		   			and  projektartikel_xd_id = ? 
	   				
	   				"""
  
  /**
   * update query for the price and quantity in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order No
   */
  def priceQtyUpdQuery = """ 
            update zb_lief_bestellung set ek_preis       = ?
                          , ek_preis_eur       = ?
                          , soll_menge       = ?
                          , aend_pers_nr       = ?
                          , letz_aend_dat      = ?  
            where  1          = 1 
            and  bestell_nr       = ? 
            and  projektartikel_xd_id = ? 
            
            """
  /**
   * update query for the price and quantity in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order No for Supplier Assignment
   */
  val  updQuery4Qty = {
    """ 
	   				update zb_lief_bestellung set 
    											 soll_menge	     = ?
		   										, aend_pers_nr       = ?
		   										, letz_aend_dat      = ?  
    											, markt_bestell_art_xd_id = ?
                        
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
		   			and  projektartikel_xd_id = ? 

	   				"""                    
  }
  
  val updQuery4QtyPrice  = {
    """ 
            update zb_lief_bestellung set 
                           soll_menge      = ?
                          , aend_pers_nr       = ?
                          , letz_aend_dat      = ?  
                          , markt_bestell_art_xd_id = ?
                        , ek_preis_eur       = ?
                        , ek_preis       = ?
            where  1          = 1 
            and  bestell_nr       = ? 
            and  projektartikel_xd_id = ? 

            """
    }
  var execIdUpdateQuery="""
     update   zb_bestellung 
     set markt_bestell_xd_id=?  
      where  bestell_typ    ='DSD'
      and bestell_status <> 'EXP'
       and tid =?
       and  BESTELL_NR =?        
     """
  val getOrdNumIfOrderExisitsQuery = {
    """   
    select bestell_nr as ordNum from zb_bestellung
      where BESTELL_DAT=trunc(?)       
      and hier_lfd_VL=? 
      and HIER_LFD=?
      and eksg_xd_id=?
      and LIEFER_DAT=trunc(?)  
      and lief_nr=?
      and BESTELL_TYP  ='DSD' 
      and lager_lief_nr = ?
      and bestell_status in ('NEW','IWO')  
      order by bestell_nr 
    
    """
  }
  

}//end of DSDOrdInsUpdGlue