package net.metrosystems.ufm.suppliercommunication.entity

import java.math.{BigDecimal => JBigDecimal}
import java.math.{BigInteger => JBigInteger}
import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date

import scala.annotation.migration
import scala.annotation.serializable
import scala.collection.JavaConversions.asScalaBuffer
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.suppliercommunication.SCScreen

@serializable
class SCPreOrdGlue(filterEnty: SCFilterEntity) extends DBGlue[SCEntity] {

  def defaultMapping = (rs: ResultSet) => SCEntity(rs.getInt("supNo"),
    rs.getString("supName"),
    rs.getString("supEmail"),
    rs.getString("supFaxCode"),
    rs.getString("supFax"),
    rs.getBoolean("supEdi"),
    rs.getString("addressStreet"),
    rs.getString("houseNumber"),
    rs.getString("postalCode"),
    rs.getString("city"),
    rs.getString("supComment"),
    rs.getString("ordNo"),
    rs.getString("dcNo"))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: SCEntity) = {}
  def update(entity: SCEntity) = {}
  def loadAll = _load("", Nil)
  
  lazy val getSCHelperGlue = new SCHelperGlue(filterEnty)

  /**Get The Pre Order Articles from List Buffer*/

  def getPreOrderArticles(orderNumber: String, con: Connection, ordType:String=null,notify:Boolean=false): ListBuffer[OrderEntity] = {
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var orderdArticleData = ListBuffer[OrderEntity]()
    var orderArticlesList = ListBuffer[OrderArticleEntity]()
    
    try {
      
      if (orderNumber != null) {
        pstmt = con.prepareStatement(preOrderArticlesQry(orderNumber))
        log.debug("GetPreOrderArticles")
        
        if(ordType==null)pstmt.setString(1, RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS)
        else pstmt.setString(1, ordType)
        rs = pstmt.executeQuery()
        var tmpPreOrdNumb = JBigInteger.ZERO
        var entity: OrderEntity = null
        
        while (rs.next()) {
          if (tmpPreOrdNumb.compareTo(new JBigInteger(rs.getString(5))) != 0) {
            entity = OrderEntity()
            entity.preOrderID_=(rs.getInt(1))
            entity.plannedDeliveryDate_=(rs.getDate(2))
            entity.deliveryDate_=(rs.getDate(2))
            entity.supplierNumberDC_=(rs.getInt(3))
            entity.dcNumber_=(rs.getInt(3))
            entity.projectXDSalesLineID_=(rs.getInt(4))
            entity.preOrderNumber_=(new JBigInteger(rs.getString(5)))
            entity.supplierNumber_=(rs.getInt(6))
            entity.orderDate_=(rs.getDate(7))
            entity.status_=(rs.getString(8))
            entity.hierarchyNumber_=(rs.getInt(10))
            entity.slNumber_=(RootApp.vl)
            if(rs.getDate("LIEFER_DAT_LETZT") != null) entity.oldDeliveryDate_=(rs.getDate("LIEFER_DAT_LETZT"))
            val holidayApproved = if (rs.getInt(26) == 0 || (rs.getInt(26).compareTo(Integer.valueOf(0)) == 0)) false else true
            entity.projectXD_=(ProjectEntity(rs.getString(27), rs.getInt(30), rs.getDate(23), rs.getDate(24), rs.getString(25), rs.getInt(8).toLong, rs.getLong(4), holidayApproved, rs.getInt(28)))
            tmpPreOrdNumb = new JBigInteger(rs.getString(5))
            orderdArticleData.+=(entity)
          }
          if (entity != null) {
            val ordentity = OrderArticleEntity()
			ordentity.deliveryDate_= (rs.getDate(2))
            ordentity.orderNumber_=(rs.getBigDecimal(5))
            ordentity.orderArticleID_=(rs.getInt(11))
            ordentity.dcNumber_=(rs.getInt(3))
            ordentity.articleNumber_=(rs.getInt(12))
            ordentity.variantNumber_=(rs.getInt(13))
            ordentity.bundleNumber_=(rs.getInt(14))
            ordentity.oldQuantity_=(rs.getBigDecimal(15))
            ordentity.oldBuyingPrice_=((rs.getBigDecimal(16)))
            ordentity.supplierNumber_=(rs.getInt(6))
            val distributedQuantity = rs.getBigDecimal(17)
            if (distributedQuantity == null) ordentity.distributedQuantity_=(JBigDecimal.ZERO)
            else ordentity.distributedQuantity_=(distributedQuantity)
            ordentity.lockedBy_=(rs.getString(18))
            ordentity.artStatus_=(rs.getString(19))
            val orderQuantity = rs.getBigDecimal(21)
            if (orderQuantity == null || orderQuantity == 0) ordentity.actualBuyingPrice_=(JBigDecimal.ZERO)
            else ordentity.actualBuyingPrice_=(rs.getBigDecimal(20))
            ordentity.projectArticleID_=(rs.getInt(22))
            if (orderQuantity == null) ordentity.actualQuantity_=(JBigDecimal.ZERO)
            else ordentity.actualQuantity_=(orderQuantity)
            ordentity.MRPPrice = (rs.getBigDecimal("mrp"))
            ordentity.VAT = (rs.getBigDecimal("ststz"))
            val hsn  = (rs.getString("hsn"))
            if(hsn != null && hsn.length > 4)
             ordentity.HSN = hsn.substring(0, 4)
              else 
             ordentity.HSN = hsn 
            ordentity.CGST = (rs.getBigDecimal("cgst"))
            ordentity.SGST = (rs.getBigDecimal("sgst"))
            ordentity.IGST = (rs.getBigDecimal("igst"))
            ordentity.CESS = (rs.getBigDecimal("cess"))
            ordentity.notifyOrd = notify
             entity.addOrderArticleList(ordentity)
          }
      }
         orderdArticleData.foreach { orderEntity => 
       orderEntity.orderArticleList = getSCHelperGlue.findEmptiesForOrderArticles(ListBuffer().++(orderEntity.orderArticleList), null, con)
      orderEntity.orderArticleList =  getSCHelperGlue.findAdditionalOrderArticleData(ListBuffer().++(orderEntity.orderArticleList), JBigInteger.valueOf(orderEntity.supplierNumber.toLong), orderEntity.dcNumber, false, orderEntity.orderDate, RootApp.vl_HierLfd, null, orderEntity.deliveryDate, false, null, RootAppConstants.PREORDER_TYP, con)
         }
         
      }
     
     
      orderdArticleData
    } //end of try
    catch {
      case sqlE: SQLException => {
        log.error("GetOrderArticles is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("GetOrderArticles is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    }
    
  }

  /**  Do Synchronization from Entity*/
  def doSync(entity: ListBuffer[OrderEntity], con: Connection): Int = {
    var retResult = 0
    try {
      entity.foreach(order => {
        updatePreOrders(order, con)
        if (order.orderArticleList != null && order.orderArticleList.size() > 0) updatePreOrdArtStatus(order, con)
        order.projectXD.status match {
          case (RootAppConstants.IN_PREPARATION | RootAppConstants.NEW) => updateProjectStatus(order, con)
          case _ => //log.info("Project status is not in InPre or NEW")
        }
      })
    } catch {
      case sqlE: SQLException => {
        retResult = -1
        log.error("doSync operation is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        retResult = -1
        log.error("Data sync operation of Pre Order is failed:" ,e)
        throw e
      }
    } finally {

    }
    retResult
  }

  /**Get updatePreOrders by using preOrderNumber */

  def updatePreOrders(order: OrderEntity, con: Connection) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updatePreOrderQry)
      pStmt.setString(1, RootAppConstants.STATUS_EXP)
      pStmt.setDate(2, DateUtil.toSqlDate(order.orderDate))
      pStmt.setString(3, UFMUtils.trim(filterEnty.userID, 12)) // updated persion
      pStmt.setLong(4, order.getPreOrderNumber.intValue())
      pStmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updatePreOrders() operation is  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("updatePreOrders() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } //end of updatePreOrders

  /** update Pre order article status to EXP using preOrderId*/
  def updatePreOrdArtStatus(order: OrderEntity, con: Connection) {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updatePreOrdArtStatusQry)
      order.getOrderArticleList.foreach(preOrdEle => {
        pStmt.setString(1, if(!order.isVTOService)RootAppConstants.STATUS_EXP else RootAppConstants.STATUS_WWS) // new Exp status
        pStmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
        /** where Clause  */
        pStmt.setLong(3, preOrdEle.projectArticleID)
        pStmt.setLong(4, order.getPreOrderNumber.intValue())
        pStmt.addBatch()
      })
      pStmt.executeBatch()
      log.debug(" article status are updated to EXP done .. for ordNr[ " + order.preOrderNumber + "]")

    } catch {
      case sqlE: SQLException => {
        log.error("updatePreOrdArtStatus() operation is  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("updatePreOrdArtStatus() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally

  }

  /** To Update Project Status to OPE if Project Status is in OPEN or INPRE */
  def updateProjectStatus(order: OrderEntity, con: Connection) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updateProjStatus)
      pStmt.setString(1, RootAppConstants.OPEN) // status
      pStmt.setString(2, UFMUtils.trim(filterEnty.userID, 12)) // updated persion
      pStmt.setLong(3, order.projectXD.proId) // project id
      pStmt.executeUpdate()

    } catch {
      case sqlE: SQLException => {
        log.error("updateProjectStatus() operation is  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("updateProjectStatus() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  }

  /**Save The Pre Orders*/
  def savePreOrders(entity: OrderEntity, con: Connection) = {
    var stmt: CallableStatement = null
    try {
      updatePreOrders(entity, con)
    } catch {
      case sqlE: SQLException => {
        log.error("savePreOrders() operation isfailed"); throw sqlE
      }
      case e: Exception => {
        log.error("savePreOrders() operation is failed")
        throw e
      }

    } finally {
      if (stmt != null) stmt.close()
    }
  }

  /**save The PreOrder Articles*/

  def savePreOrderArticle(entity: OrderArticleEntity, con: Connection) = {
    var stmt: CallableStatement = null
    try {
      var preOrderArticleId = entity.orderArticleID
      val preOrderArticle = preparePreOrderArticles(entity, con)
      if (preOrderArticle.actualQuantity != null && preOrderArticle.actualQuantity.intValue() > 0) {

        insertPreOrderArticle(entity, con)
        preOrderArticleId = preOrderArticle.orderArticleID
        if (entity.getOrderArticleID() == 0)
          writeInMesgTable("STOCK_ORDERING", "first save stock order article: " + preOrderArticle.articleNumber + ", " + preOrderArticle.variantNumber + ", " + preOrderArticle.bundleNumber + " (stock order: " + preOrderArticle.orderNumber + ")", RootAppConstants.PRIORITY_INFO, "", con)

      } else {
        deletePreOrders(preOrderArticle.orderArticleID, con)
      }
      entity.orderArticleID_=(preOrderArticleId)
    } catch {
      case sqlE: SQLException => {
        log.error("savePreOrders() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("savePreOrders() operation is failed")

        throw e
      }

    } finally {
      if (stmt != null) stmt.close()
    }
  }

  /**  Insert Pre Orders*/

  def insertPreOrders(con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      /** Get the required insert query to insert records in zb_t_markt_best_temp_xd */
      log.debug(" insertParentRecords=> parentTID:" + " order no: " + filterEnty.ordNoInCondition + " ")
      pstmt = con.prepareStatement(insertPreOrderQuery)
      log.debug(" parentQuery:" + insertPreOrderQuery)
      //  pstmt.setLong(1, filterEnty.tid) //tid
      pstmt.setInt(2, filterEnty.ordNoInCondition.toInt) //bestell_nr
      pstmt.setString(3, filterEnty.ordType) //bestell_typ
      pstmt.setDate(4, DateUtil.toSqlDate()) //bestell_dat
      pstmt.setDate(5, DateUtil.toSqlDate(filterEnty.deliveryDate)) //liefer_dat 
      pstmt.setInt(6, filterEnty.supNo.toInt) //lief_nr
      pstmt.setString(7, "IWO") //bestell_status
      pstmt.setInt(8, filterEnty.puar) //eksg_xd_id
      pstmt.setInt(9, filterEnty.storeHierNo) //store hier_lfd
      pstmt.setInt(10, filterEnty.slHierNo) //vl hier_lfd
      //pstmt.setString(11, RootAppConstants.Fax_NEW) //fax_status
      /** To set the maintenance fields */
      pstmt.setString(11, filterEnty.userID) //erst_pers_nr
      // pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date())) //erst_dat
      pstmt.setString(12, filterEnty.userID) //aend_pers_nr
      pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date())) //letz_aend_dat
      /** To execute the query to update a record*/
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("insertPreOrders() is failed :" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertPreOrders() is failed :" ,e)
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } //end of insertPreOrders

  /**Insert Pre Order Article of SCPreOrdGlue*/

  def insertPreOrderArticle(orderArt: OrderArticleEntity, con: Connection): Int = {
    var result = 1
    var pstmt: PreparedStatement = null
    try {
      log.debug(" insertPreOrderArticle => parentTID order no:" + filterEnty.ordNoInCondition + " ")
      pstmt = con.prepareStatement(preOrdArticleQuery)
      log.debug(" child Query:" + preOrdArticleQuery)

      //   pstmt.setLong(1, filterEnty.tid) //tid
      pstmt.setInt(2, filterEnty.ordNoInCondition.toInt) //bestell_nr
      pstmt.setString(3, filterEnty.ordType) //bestell_typ
      pstmt.setInt(4, orderArt.articleNumber) //article no
      pstmt.setInt(5, orderArt.variantNumber) //var no 
      pstmt.setInt(6, orderArt.bundleNumber) //gebi no
      pstmt.setBigDecimal(7, orderArt.actualQuantity) //soll menge
      pstmt.setBigDecimal(8, orderArt.actualBuyingPrice) //price in Eur
      pstmt.setBigDecimal(9, orderArt.actualBuyingPrice) //price
      /** To set the maintenance fields */
      pstmt.setString(10, filterEnty.userID) //erst_pers_nr
      //pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date())) //erst_dat
      pstmt.setString(11, filterEnty.userID) //aend_pers_nr
      pstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date())) //letz_aend_dat
      pstmt.setLong(13, orderArt.projectArticleID) //projektartikel_xd_id

      /** To execute the query to insert the child a records*/

      pstmt.executeBatch()
      result = 0
    } catch {
      case sqlE: SQLException => {
        log.error("insertPreOrderArticle is failed ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertPreOrderArticle is failed ")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } //end of insertChildRecords

  /**Get deletePreOrders by using preOrderID */

  def deletePreOrders(preOrderId: Long, con: Connection) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(deletePreOrd(RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS))
      pStmt.setLong(1, preOrderId)
      pStmt.executeQuery()
    } catch {
      case sqlE: SQLException => {
        log.error("deletePreOrders() operation has  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("deletePreOrders() operation has  failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } //end of deletePreOrders

  /**Get deletePreOrderArticle by using preOrderID */

  def deletePreOrderArticle(orderArticleID: Long, con: Connection) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(deletePreOrdArticle(RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS))
      pStmt.setLong(1, orderArticleID)
      pStmt.executeQuery()
    } catch {
      case sqlE: SQLException => {
        log.error("deletePreOrderArticle() operation has  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("deletePreOrderArticle() operation has failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } //End of deletePreOrderArticle

  /** Messages Write in Table*/

  def writeInMesgTable(messageType: String, message: String, priority: String, sqlError: String, con: Connection) = {
    var stmt: CallableStatement = null
    try {
      stmt = con.prepareCall("{call ZB010K01.log_msg(?,?,?,?)}")
      stmt.setString(1, messageType);
      stmt.setString(2, message);
      stmt.setString(3, priority);
      stmt.setString(4, sqlError);
      stmt.execute();
    } catch {
      case sqlE: SQLException => {
        log.error("writeInMesgTable() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("writeInMesgTable() operation is failed")
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    }
  }

  /**Prepare Pre Orders from Entity*/

  def preparePreOrder(entity: OrderEntity, con: Connection): OrderEntity = {
    var preparedEntity: OrderEntity = null
    if (entity.getPreOrderID() != 0)
      preparedEntity = findStockOrder(entity.getPreOrderID(), con)

    preparedEntity.preOrderID_=(entity.preOrderID)
    preparedEntity.deliveryDate_=(entity.plannedDeliveryDate)
    preparedEntity.orderDate_=(DateUtil.toSqlDate())
    preparedEntity.preOrderNumber_=(entity.preOrderNumber)
    preparedEntity.supplierNumber_=(entity.supplierNumber)
    preparedEntity.dcNumber_=(entity.dcNumber)
    preparedEntity.projectXDSalesLineID_=(entity.projectXDSalesLineID)

    if (entity.getStatus() != null && entity.getStatus().equals(RootAppConstants.STATUS_PRE_ORDER_EXPORTED))
      preparedEntity.status_=(RootAppConstants.STATUS_PRE_ORDER_EXPORTED)
    else
      preparedEntity.status_=(RootAppConstants.STATUS_PRE_ORDER_NEW)

    preparedEntity
  }

  /**Find Stock Orders from SCPreOrdGlue*/

  def findStockOrder(orderId: Long, con: Connection): OrderEntity = {
    var pstmt: PreparedStatement = null

    try {
      val preOrder = OrderEntity()
      if (orderId != 0) {
        log.debug("FindStockOrder" + orderId)
        pstmt = con.prepareStatement(preOrderQry)
        pstmt.setLong(1, orderId)
        pstmt.setString(2, RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS)
        var rs = pstmt.executeQuery()
        while (rs.next()) {
          preOrder.preOrderID_=(rs.getInt(1))
          preOrder.preOrderNumber_=(new JBigInteger(rs.getString(2)))
          preOrder.orderDate_=(rs.getDate(3))
          preOrder.deliveryDate_=(rs.getDate(4))
          preOrder.status_=(rs.getString(5))
          preOrder.supplierNumber_=(rs.getInt(6))
          preOrder.dcNumber_=(rs.getInt(7))
          preOrder.projectXDSalesLineID_=(rs.getInt(8))
        }
      }
      preOrder
    } //end of try
    catch {
      case sqlE: SQLException => {
        log.error("GetPreOrder is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("GetPreOrder is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
  }

  /**Prepare Pre Order Articles from Entity*/

  def preparePreOrderArticles(entity: OrderArticleEntity, con: Connection): OrderArticleEntity = {
    var preparedEntity: OrderArticleEntity = null
    if (entity.getOrderArticleID != 0)
      preparedEntity = findStockOrderArticle(entity.getOrderArticleID(), con)

    preparedEntity.orderArticleID_=(entity.orderArticleID)

    preparedEntity.orderID_=(entity.orderID) // need to set preOrder object like entity

    preparedEntity.projectArticleID_=(entity.projectArticleID) // need to set projectXD object like entity

    preparedEntity.actualQuantity_=(entity.actualQuantity)
    preparedEntity.lockedBy_=(entity.lockedBy)

    if (entity.distributedQuantity == null) preparedEntity.distributedQuantity_=(JBigDecimal.ZERO)
    else preparedEntity.distributedQuantity_=(entity.distributedQuantity)

    if (entity.projectArticleID == 0) {
      if (entity.status != null)
        preparedEntity.status_=(entity.status)
    }
    if (entity.actualBuyingPrice != null)
      preparedEntity.actualBuyingPrice_=(entity.actualBuyingPrice)

    preparedEntity
  }

  /**Find StockOrderArticle through Order Article Id*/

  def findStockOrderArticle(orderArtId: Long, con: Connection): OrderArticleEntity = {
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      val preOrderArt = OrderArticleEntity()
      if (orderArtId != 0) {
        log.debug("FindStockOrderArticle" + orderArtId)
        pstmt = con.prepareStatement(preOrderArtQry)
        pstmt.setLong(1, orderArtId)
        pstmt.setString(2, RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS)
        pstmt.setString(3, RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS)
        rs = pstmt.executeQuery()
        while (rs.next()) {
          val entity = OrderEntity()
          entity.preOrderID_=(rs.getInt(12))
          entity.projectXDSalesLineID_=(rs.getInt(13))
          entity.deliveryDate_=(rs.getDate(16))
          entity.orderDate_=(rs.getDate(15))
          entity.preOrderNumber_=(new JBigInteger(rs.getString(14)))
          entity.status_=(rs.getString(19))
          entity.plannedDeliveryDate_=(rs.getDate(2))
          entity.supplierNumber_=(rs.getInt(17))
          entity.dcNumber_=(rs.getInt(18))

          preOrderArt.setOrderArticleID(rs.getInt(11))
          //preOrderArt.setOrderID(rs.getInt(11)) need to preOrder object like entity
          preOrderArt.projectArticleID_=(rs.getInt(3))
          preOrderArt.actualBuyingPrice_=(rs.getBigDecimal(7))
          preOrderArt.distributedQuantity_=(rs.getBigDecimal(6))
          preOrderArt.lockedBy_=(rs.getString(10))
          preOrderArt.actualQuantity_=(rs.getBigDecimal(4))
          preOrderArt.oldBuyingPrice_=(rs.getBigDecimal(9))
          preOrderArt.oldQuantity_=(rs.getBigDecimal(8))
          preOrderArt.status_=(rs.getString(11))
        }
      }
      preOrderArt
    } //end of try
    catch {
      case sqlE: SQLException => {
        log.error("GetPreOrder is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("GetPreOrder is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    }
  }

  /**Find PreORder Distribution Update Data*/

  def findPreOrderDistributionUpdateData(supplierNumber: Integer, orderDate: Date, deliveryDate: Date, slHierarchyNumber: Integer, country: String, puar: Integer,
    dcNumber: Integer, deliveryDateUntil: Date, con: Connection): ListBuffer[OrderArticleEntity] = {
    var orderArticles = ListBuffer[OrderArticleEntity]()
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      val qry = preOrderDisbQry + getClause(dcNumber, supplierNumber, orderDate, deliveryDate, deliveryDateUntil)
      pstmt = con.prepareStatement(qry)
      log.debug("FindPreOrderDistributionUpdateData Query:" + preOrderDisbQry + getClause(dcNumber, supplierNumber, orderDate, deliveryDate, deliveryDateUntil))
      pstmt.setInt(1, puar)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        val orderArticle = new OrderArticleEntity()
        orderArticle.dcNumber_=(rs.getInt(1))
        orderArticle.orderNumber_=(rs.getBigDecimal(2))
        orderArticle.articleNumber_=(rs.getInt(3))
        orderArticle.variantNumber_=(rs.getInt(4))
        orderArticle.bundleNumber_=(rs.getInt(5))
        orderArticle.actualQuantity_=(rs.getBigDecimal(6))
        orderArticle.actualBuyingPrice_=(rs.getBigDecimal(7))
        orderArticle.oldQuantity_=(rs.getBigDecimal(8))
        orderArticle.supplierNumber_=(rs.getInt(9))
        orderArticle.orderDate_=(rs.getDate(10))
        orderArticle.storeName_=(rs.getString(11))
        orderArticle.storeNumber_=(new JBigInteger(rs.getString(12)))
        orderArticle.supplierName_=(rs.getString(13))
        orderArticle.artStatus_=(rs.getString(14))
        orderArticle.deliveryDate_=(rs.getDate(15))
        orderArticle.oldDeliveryDate_=(rs.getDate(16))
        orderArticle.paxd_=(false);
        orderArticle.emptyArticle_=(false)
        orderArticle.puar_=(new JBigInteger(puar.toString()))
        orderArticle.slHierarchyNumber_=(new JBigInteger(slHierarchyNumber.toString()))
        orderArticles.+=(orderArticle)
      }
      if (orderArticles == null || orderArticles.isEmpty) {

      }
    } catch {
      case e: Exception => throw e
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    }
    orderArticles
  }

  /**Get The Clause various Parameters through OrderDate or DeliveryDate*/

  def getClause(dcNumber: Integer, supplierNumber: Integer, orderDate: Date, deliveryDate: Date, deliveryDateUntil: Date): StringBuffer = {
    var queryString = new StringBuffer()
    if (dcNumber != null)
      queryString.append(" AND distributionOrder.lager_lief_nr = " + dcNumber)
    if (supplierNumber != 0)
      queryString.append(" AND stockOrder.lief_nr = " + supplierNumber)
    if (orderDate != null)
      queryString.append(" AND TRUNC(distributionOrder.bestell_dat) = \'" + DateUtil.getQueryDate(orderDate) + "\'")
    if (deliveryDate != null && deliveryDateUntil == null)
      queryString.append(" AND TRUNC(distributionOrder.liefer_dat) >= \'" + DateUtil.getQueryDate(deliveryDate) + "\'")
    else if (deliveryDate != null && deliveryDateUntil != null)
      queryString.append(" AND TRUNC(distributionOrder.liefer_dat) >= \'" + DateUtil.getQueryDate(deliveryDate) + "\' AND TRUNC(distributionOrder.liefer_dat) <= \'" + DateUtil.getQueryDate(deliveryDateUntil) + "\'")

    queryString.append(" AND (distributionOrder.bestell_typ = '")
    queryString.append(RootAppConstants.ORDER_TYPE_PRE_ORDER_DISTR_STRING + "'")
    queryString.append(" OR distributionOrder.bestell_typ = '")
    queryString.append(RootAppConstants.SSSO_TYP + "'")
    queryString.append(" OR distributionOrder.bestell_typ = '")
    queryString.append(RootAppConstants.ORDER_TYPE_STOCK_ASSIGN_STRING_UFMPLUS + "'")
    queryString.append(" OR (distributionOrder.bestell_typ = '")
    queryString.append(RootAppConstants.ORDER_TYPE_BBXD_STORE_ORDER_STRING_UFMPLUS + "'))")
    queryString.append(" AND distributionArticle.status in('");
    queryString.append(RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_QUANTITY_UPDATED)
    queryString.append("','" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED)
    queryString.append("','" + RootAppConstants.STATUS_PRE_ORDER_PRE_DEL_UPDATED)
    queryString.append("','" + RootAppConstants.STATUS_DAT_UPD + "')")
    queryString.append(" AND (UPPER(stockArticle.artikel_status) != '" + RootAppConstants.STATUS_PRE_ORDER_ART_CLOSED + "' OR stockArticle.artikel_status IS NULL)")
    queryString.append(" GROUP BY distributionArticle.projektartikel_xd_id, distributionOrder.lager_lief_nr, stockOrder.bestell_nr, projectArticle.art_nr, projectArticle.gebi_nr, projectArticle.var, stockArticle.ek_preis_eur, distributionArticle.letzte_ges_menge, stockOrder.lief_nr, distributionOrder.bestell_dat, store.bname, store.bkz, NVL(supplier.lief_match_name, ''),distributionArticle.status,distributionOrder.liefer_dat,distributionOrder.liefer_dat_letzt")
    queryString.append(" ORDER BY stockOrder.bestell_nr, distributionOrder.lager_lief_nr ")

    queryString
  } //end of getClause

  /**
   * Performs export functionality
   */

  def exportPreOrders(ordNo: Long, con: Connection) = {
    var stmt: CallableStatement = null
    try {
      stmt = con.prepareCall("{? = call ZB150K01.export_105_preorder(?)}")
      log.debug(" exportPreOrders: procedure  {? = call ZB150K01.export_105_preorder(?)}")
      log.debug("Export a Pre order with Order day : " + DateUtil.toSqlDate())
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      //set Input parameters
      stmt.setLong(2, ordNo)
      // Execute the procedure call 
      stmt.execute()
      val msg = stmt.getString(1)
      msg
    } catch {
      case sqlE: SQLException => {
        log.error("exportPreOrders() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("exportPreOrders() operation is failed")
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
  } //end of exportPreOrders

  /**
   * Gets the stock order update data for selected supplier
   */

  def getPreOrdUpdDataForSelSuplr(con: Connection, suplrNo: Long ,updMode: String,ms:SCScreen, ordList:String): ListBuffer[OrderEntity] = {
    val preOrdUpdData = ListBuffer[OrderEntity]()
    var pStmtUpdData: PreparedStatement = null
    var rsUpdData: java.sql.ResultSet = null

    try {
      val updateQry =   getPreOrdUpdDataForSelSuplrQry(suplrNo, updMode,ordList, ms)+ getPreOrdUpdDataForSelSuplrOrdByQry
      pStmtUpdData = con.prepareStatement(updateQry)
      log.debug("Get Pre Order Update data for selected supplier Query:\n" + updateQry)
      pStmtUpdData.setLong(1, suplrNo)
      var index = 2     
      if (filterEnty.ordDate != null && !filterEnty.ordDate.toString().trim().equals("")) {
        pStmtUpdData.setDate(index, DateUtil.toSqlDate(filterEnty.ordDate))
        index += 1
      }
      if (filterEnty.dcNo != 0) {
        pStmtUpdData.setInt(index, filterEnty.dcNo)
        index += 1
      }
      if (filterEnty.deliveryDate != null && !filterEnty.deliveryDate.toString().trim().equals("") && filterEnty.delDateUntil == null) {
        pStmtUpdData.setDate(index, DateUtil.toSqlDate(filterEnty.deliveryDate))
        index += 1
      } else if (filterEnty.delDateUntil != null && !filterEnty.delDateUntil.toString().trim().equals("") && filterEnty.deliveryDate == null) {
        pStmtUpdData.setDate(index, DateUtil.toSqlDate(filterEnty.delDateUntil))
        index += 1
      } else if (filterEnty.deliveryDate != null && !filterEnty.deliveryDate.toString().trim().equals("") && filterEnty.delDateUntil != null && !filterEnty.delDateUntil.toString().trim().equals("")) {
        pStmtUpdData.setDate(index, DateUtil.toSqlDate(filterEnty.deliveryDate))
        index += 1
        pStmtUpdData.setDate(index, DateUtil.toSqlDate(filterEnty.delDateUntil))
        index += 1
      }
      pStmtUpdData.setInt(index, filterEnty.puar)
      index += 1
      pStmtUpdData.setInt(index, filterEnty.slHierNo)
      index += 1
      
      if(filterEnty.isReportForAllArticles  && (filterEnty.ordNoInCondition != null && !filterEnty.ordNoInCondition.toString().trim().equals("")||(filterEnty.ordNoInCondition4StockSupEx != null && !filterEnty.ordNoInCondition4StockSupEx.toString().trim().equals("")))){
        
        pStmtUpdData.setLong(index, suplrNo)
      index += 1
      if (filterEnty.ordDate != null && !filterEnty.ordDate.toString().trim().equals("")) {
        pStmtUpdData.setDate(index, DateUtil.toSqlDate(filterEnty.ordDate))
        index += 1
      }
      if (filterEnty.dcNo != 0) {
        pStmtUpdData.setInt(index, filterEnty.dcNo)
        index += 1
      }
      if (filterEnty.deliveryDate != null && !filterEnty.deliveryDate.toString().trim().equals("") && filterEnty.delDateUntil == null) {
        pStmtUpdData.setDate(index, DateUtil.toSqlDate(filterEnty.deliveryDate))
        index += 1
      } else if (filterEnty.delDateUntil != null && !filterEnty.delDateUntil.toString().trim().equals("") && filterEnty.deliveryDate == null) {
        pStmtUpdData.setDate(index, DateUtil.toSqlDate(filterEnty.delDateUntil))
        index += 1
      } else if (filterEnty.deliveryDate != null && !filterEnty.deliveryDate.toString().trim().equals("") && filterEnty.delDateUntil != null && !filterEnty.delDateUntil.toString().trim().equals("")) {
        pStmtUpdData.setDate(index, DateUtil.toSqlDate(filterEnty.deliveryDate))
        index += 1
        pStmtUpdData.setDate(index, DateUtil.toSqlDate(filterEnty.delDateUntil))
        index += 1
      }
      pStmtUpdData.setInt(index, filterEnty.puar)
      index += 1
      pStmtUpdData.setInt(index, filterEnty.slHierNo)
      index += 1
      }
      
      rsUpdData = pStmtUpdData.executeQuery()
      var tmpPreOrdNumb = JBigDecimal.ZERO
      var ordEnty: OrderEntity = null
      while (rsUpdData.next()) {
        if (tmpPreOrdNumb.compareTo(rsUpdData.getBigDecimal(17)) != 0) {
          ordEnty = OrderEntity()
          ordEnty.orderDate_=(DateUtil.toUtilDate(rsUpdData.getDate(14)))
          ordEnty.plannedDeliveryDate_=(DateUtil.toUtilDate(rsUpdData.getDate(15)))
          ordEnty.deliveryDate_=(DateUtil.toUtilDate(rsUpdData.getDate(15)))
          ordEnty.supplierNumber_=(suplrNo.intValue)
          ordEnty.supplierNumberDC_=(rsUpdData.getInt(16))
          ordEnty.dcNumber_=(rsUpdData.getInt(16))
          ordEnty.preOrderNumber_=(rsUpdData.getBigDecimal(17).toBigInteger())
          ordEnty.slHierarchyNumber_=(new JBigInteger(filterEnty.slHierNo.toString))
          ordEnty.puar_=(new JBigInteger(filterEnty.puar.toString))
          ordEnty.status_=(rsUpdData.getString(18))
          if(rsUpdData.getDate(19) != null) ordEnty.oldDeliveryDate_=(DateUtil.toUtilDate(rsUpdData.getDate(19)))
          ordEnty.actualPreOrderNumber_=(rsUpdData.getBigDecimal(20).toBigInteger())
          tmpPreOrdNumb = rsUpdData.getBigDecimal(17)
          preOrdUpdData.+=(ordEnty)
        }
        if (ordEnty != null) {
          val ordArtEnty = OrderArticleEntity()
          ordArtEnty.orderArticleID_=(rsUpdData.getLong(1))
          ordArtEnty.orderID_=(rsUpdData.getLong(2))
          ordArtEnty.articleNumber_=(rsUpdData.getInt(3))
          ordArtEnty.variantNumber_=(rsUpdData.getInt(4))
          ordArtEnty.bundleNumber_=(rsUpdData.getInt(5))
          ordArtEnty.oldQuantity_=(rsUpdData.getBigDecimal(6))
          ordArtEnty.oldBuyingPrice_=(rsUpdData.getBigDecimal(7))
          ordArtEnty.orderNumber_=(rsUpdData.getBigDecimal(20))
          ordArtEnty.supplierNumber_=(suplrNo.intValue)
          
        
                ordArtEnty.actualBuyingPrice_=(rsUpdData.getBigDecimal(11))
                ordArtEnty.artStatus_=(rsUpdData.getString(10))
                ordArtEnty.deliveryDate_=(rsUpdData.getDate(15))
                ordArtEnty.orderDate_=(rsUpdData.getDate(14))
                ordArtEnty.dcNumber_=(rsUpdData.getInt(16))
                ordArtEnty.emptyArticle_=(false)
               
                ordArtEnty.supplierPosition_=(ordEnty.supplierPosition)
               // ordArtEnty.country_=(country)
                ordArtEnty.moq_=(rsUpdData.getBigDecimal(20))
               /* ordArtEnty.multiple_=(preOrderArticle.multiple)
                ordArtEnty.supplierPosition_=(preOrderArticle.supplierPosition)
                ordArtEnty.supplierArticleNumber_=(preOrderArticle.supplierArticleNumber)
                ordArtEnty.buyingEAN_=(preOrderArticle.buyingEAN)
                ordArtEnty.variantDescription_=(preOrderArticle.variantDescription)
                ordArtEnty.bundleDescriptionCombined_=(preOrderArticle.bundleDescription)
          */
           ordArtEnty.MRPPrice = (rsUpdData.getBigDecimal("mrp"))
            ordArtEnty.VAT = (rsUpdData.getBigDecimal("ststz"))
            val hsn  = (rsUpdData.getString("hsn"))
            if(hsn != null && hsn.length > 4)
             ordArtEnty.HSN = hsn.substring(0, 4)
              else 
             ordArtEnty.HSN = hsn 
            ordArtEnty.CGST = (rsUpdData.getBigDecimal("cgst"))
            ordArtEnty.SGST = (rsUpdData.getBigDecimal("sgst"))
            ordArtEnty.IGST = (rsUpdData.getBigDecimal("igst"))
            ordArtEnty.CESS = (rsUpdData.getBigDecimal("cess"))

          (rsUpdData.getBigDecimal(8) == null) match {
            case true => ordArtEnty.distributedQuantity_=(JBigDecimal.ZERO)
            case false => ordArtEnty.distributedQuantity_=(rsUpdData.getBigDecimal(8))
          }

          ordArtEnty.lockedBy_=(rsUpdData.getString(9))
          ordArtEnty.status_=(rsUpdData.getString(10))

          if (rsUpdData.getBigDecimal(11) != null)
            ordArtEnty.actualBuyingPrice_=((rsUpdData.getBigDecimal(11)))

          if (rsUpdData.getBigDecimal(12) == null)
            ordArtEnty.actualQuantity_=(JBigDecimal.ZERO)
          else
            ordArtEnty.actualQuantity_=(rsUpdData.getBigDecimal(12))

          ordArtEnty.projectArticleID_=(rsUpdData.getLong(13))
          (ordEnty.orderArticleList != null) match {
            case true => ordEnty.orderArticleList.+=(ordArtEnty)
            case false => ordEnty.orderArticleList = ListBuffer[OrderArticleEntity](ordArtEnty)
          }
        }
      }
      
      preOrdUpdData.foreach { orderEntity => 
      var orderEntityList = orderEntity._getOrderArticleList()
      orderEntity.orderArticleList = getSCHelperGlue.findEmptiesForOrderArticles(ListBuffer().++(orderEntity.orderArticleList), null, con)
      orderEntity.orderArticleList =  getSCHelperGlue.findAdditionalOrderArticleData(ListBuffer().++(orderEntity.orderArticleList), JBigInteger.valueOf(suplrNo), 0, false, ordEnty.orderDate, RootApp.vl_HierLfd, null, ordEnty.plannedDeliveryDate, (filterEnty.mode.trim() == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY && !filterEnty.isResendOnly ), null, RootAppConstants.PREORDER_TYP, con)
    }
      if (!(preOrdUpdData.size > 0)) {} //feedback message "No data found"
    } catch {
      case e: Exception => {
        log.error("GetPreOrdUpdDataForSelSuplr has Failed" ,e)
      }
    } finally {
      if (pStmtUpdData != null) pStmtUpdData.close()
      if (rsUpdData != null) rsUpdData.close()
    }
    preOrdUpdData
  }
  
  /** Get Pre Order Update Data For Sel Supplier query*/

  def getPreOrdUpdDataForSelSuplrQry(suplrNo: Long, updMode: String,ordList:String, ms:SCScreen) = {

    var params = ""
    var vorbestParams = ""
    var vorbestParamsOrd = ""
    params.+=(" AND stock.lief_nr = ? ")
    if(ordList != null && !ordList.isEmpty())params.+=(s"AND stock.bestell_nr in ($ordList)")
    if (filterEnty.ordDate != null && !filterEnty.ordDate.toString().trim().equals(""))
      params.+=(" AND stock.bestell_dat = TRUNC(?) ")

    if (filterEnty.dcNo != 0)
      params.+=(" AND stock.lager_lief_nr = ? ")

    if (filterEnty.deliveryDate != null && !filterEnty.deliveryDate.toString().trim().equals("") && filterEnty.delDateUntil == null)
      params.+=(" AND stock.liefer_dat = TRUNC(?) ")
    else if (filterEnty.delDateUntil != null && !filterEnty.delDateUntil.toString().trim().equals("") && filterEnty.deliveryDate == null)
      params.+=(" AND stock.liefer_dat = TRUNC(?) ")
    else if (filterEnty.deliveryDate != null && !filterEnty.deliveryDate.toString().trim().equals("") && filterEnty.delDateUntil != null && !filterEnty.delDateUntil.toString().trim().equals(""))
      params.+=(" AND stock.liefer_dat >= TRUNC(?) AND stock.liefer_dat <= TRUNC(?) ")

    params.+=(" AND eksg.eksg = ? ")
    params.+=(" AND vl.hier_lfd = ? ")
    if(ms.omStockOrderConfirmNotify)params.+=("AND stock.bestell_status IN ('" + RootAppConstants.STATUS_NOTIFIED + "')")
    else params.+=(" AND stock.bestell_status IN ('" + RootAppConstants.STATUS_PRE_ORDER_EXPORTED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED + "','"+"DAT_UPD"+"','" + RootAppConstants.STATUS_DEL + "')")

    vorbestParams.+= (params) 

    filterEnty.isReportForAllArticles match {
      case true => {
        
        if (filterEnty.ordNoInCondition4Stock != null && !filterEnty.ordNoInCondition4Stock.toString().trim().equals("")) {
          if ((filterEnty.ordNoInCondition != null && !filterEnty.ordNoInCondition.toString().trim().equals("")) && (filterEnty.ordNoInCondition4StockSupEx != null && !filterEnty.ordNoInCondition4StockSupEx.toString().trim().equals(""))) {
            filterEnty.ordNoInCondition = filterEnty.ordNoInCondition4StockSupEx + "," + filterEnty.ordNoInCondition
            filterEnty.ordNoInCondition4StockSupEx = ""
          }
        }
        if (filterEnty.ordNoInCondition != null && !filterEnty.ordNoInCondition.toString().trim().equals("")) {
          params.+=(" AND stock.bestell_nr IN(" + filterEnty.ordNoInCondition + ")")
          params.+=(getAssortArtMoveQry(vorbestParams))
        } else if (filterEnty.ordNoInCondition4StockSupEx != null && !filterEnty.ordNoInCondition4StockSupEx.toString().trim().equals("")) {
          params.+=(" AND stock.bestell_nr IN(" + filterEnty.ordNoInCondition4StockSupEx + ")")
          params.+=(getAssortArtMoveQrySuppExchange(vorbestParams))
        }

      }
      case false => {
        if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_OM))
          params.+=(" AND ( stock_art.artikel_status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "'   OR   stock_art.artikel_status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED + "') ")
        else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE))
          params.+=(" AND stock_art.artikel_status IN('" + RootAppConstants.STATUS_PRE_ORDER_ART_PRICE_UPDATED + "')")
        else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_QUANTITY))
          params.+=(" AND stock_art.artikel_status IN('" + RootAppConstants.STATUS_PRE_ORDER_ART_QUANTITY_UPDATED + "')")
        // need to change status for accept both price/Qty update
        else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE_QUANTITY)){
          //params.+=(" AND stock_art.artikel_status IN('" + RootAppConstants.STATUS_PRE_ORDER_ART_PRICE_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_QUANTITY_UPDATED + "' ,'" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED + "','" + RootAppConstants.STATUS_PR_QU_UPD + "')")
           params.+=("  AND (stock_art.artikel_status is null or stock_art.artikel_status IN('" + RootAppConstants.STATUS_PRE_ORDER_ART_PRICE_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_QUANTITY_UPDATED + "' ,'" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED + "','" + RootAppConstants.STATUS_PR_QU_UPD + "','" + RootAppConstants.STATUS_NOTIFY +"','"+RootAppConstants.STATUS_NOTIFY_ADD+ "','" +RootAppConstants.STATUS_NOTIFY_DEL + "'))")
        } else log.error("Invalid Mode found")
      }
    }

    //    if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_OM))
    //      params.+=(" AND ( stock_art.artikel_status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "'   OR   stock_art.artikel_status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED + "') ")
    //    else
    //    if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE))
    //      params.+=(" AND stock_art.artikel_status IN('" + RootAppConstants.STATUS_PRE_ORDER_ART_PRICE_UPDATED + "')")
    //    else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_QUANTITY))
    //      params.+=(" AND stock_art.artikel_status IN('" + RootAppConstants.STATUS_PRE_ORDER_ART_QUANTITY_UPDATED + "')")
    //    // need to change status for accept both price/Qty update
    //    else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE_QUANTITY))
    //      params.+=(" AND stock_art.artikel_status IN('" + RootAppConstants.STATUS_PRE_ORDER_ART_PRICE_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_QUANTITY_UPDATED + "' ,'" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED + "','" + RootAppConstants.STATUS_PR_QU_UPD + "')")
    //    else log.error("Invalid Mode found")



    """ SELECT * FROM (SELECT DISTINCT
		 stock_art.vorbest_art_xd_id,
		 stock_art.vorbest_xd_id,
		 stock_art.art_nr,
		 stock_art.var,
		 stock_art.gebi_nr,
		 stock_art.bestell_menge_letzt,
		 decode(stock_art.ek_preis_eur_letzt,null,stock_art.ek_preis_eur_letzt,0,null,stock_art.ek_preis_eur_letzt),
		 stock_art.verteilte_menge,
		 stock_art.pers_nr_sperr,
		 stock_art.artikel_status,
		 stock_art.ek_preis_eur,
		 stock_art.bestell_menge,
		 stock_art.projektartikel_xd_id,
		 stock.bestell_dat,
		 stock.liefer_dat,
		 stock.lager_lief_nr,
		 case when stock_art.vorbest_xd_id is not null then stock_art.vorbest_xd_id else  stock.bestell_nr end as ordNr4Disp,
		 stock.bestell_status,
    	 stock.liefer_dat_letzt,
       stock.bestell_nr actualOrdNr,
       stock_art.mrp,
       stock_art.ststz,
       stock_art.hsn,
       stock_art.cgst,
       stock_art.sgst,
       stock_art.igst,
       stock_art.cess
		
    	 FROM
    	 zb_bestellung stock,
    	 zb_lief_bestellung stock_art,
    	 zb_projekte_vl_xd proj_vl,
    	 zb_vl vl,
    	 zb_projekte_xd proj,
    	 zb_eksg_xd eksg
    	 WHERE
    	 stock.bestell_typ = '""" + RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS + """'
    	 AND stock.tid = stock_art.tid
    	 AND stock.projekt_vl_xd_id = proj_vl.projekt_vl_xd_id
    	 AND vl.vl_id = proj_vl.vl_id
    	 AND proj.projekt_xd_id = proj_vl.projekt_xd_id
    	 AND proj.eksg_xd_id = eksg.eksg_xd_id 
    	 AND NVL(stock_art.artikel_status,'NEW') !='CLO'
        """.concat(params).concat("")
    	 
                         
        
        
              
  }

  def  getAssortArtMoveQry(vorbestParams:String  ) :String =  {
    
    """ union 

            SELECT DISTINCT
                 stock_art.vorbest_art_xd_id,
                 stock_art.vorbest_xd_id,
                 stock_art.art_nr,
                 stock_art.var,
                 stock_art.gebi_nr,
                 stock_art.bestell_menge_letzt,
                 decode(stock_art.ek_preis_eur_letzt,null,stock_art.ek_preis_eur_letzt,0,null,stock_art.ek_preis_eur_letzt),
                 stock_art.verteilte_menge,
                 stock_art.pers_nr_sperr,
                 stock_art.artikel_status,
                 stock_art.ek_preis_eur,
                 stock_art.bestell_menge,
                 stock_art.projektartikel_xd_id,
                 stock.bestell_dat,
                 stock.liefer_dat,
                 stock.lager_lief_nr,
                 case when stock_art.vorbest_xd_id is not null then stock_art.vorbest_xd_id else  stock.bestell_nr end as ordNr4Disp,
                 stock.bestell_status,
                 stock.liefer_dat_letzt,
       			     stock.bestell_nr actualOrdNr,
                 stock_art.mrp,
                 stock_art.ststz,
                 stock_art.hsn,
                 stock_art.cgst,
                 stock_art.sgst,
                 stock_art.igst,
                 stock_art.cess
                
                   FROM
                   zb_bestellung stock,
                   zb_lief_bestellung stock_art,
                   zb_projekte_vl_xd proj_vl,
                   zb_vl vl,
                   zb_projekte_xd proj,
                   zb_eksg_xd eksg
                   WHERE
                   stock.bestell_typ = '""" + RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS + """'
                   AND stock.tid = stock_art.tid
                   AND stock.projekt_vl_xd_id = proj_vl.projekt_vl_xd_id
                   AND vl.vl_id = proj_vl.vl_id
                   AND proj.projekt_xd_id = proj_vl.projekt_xd_id
                   AND proj.eksg_xd_id = eksg.eksg_xd_id 
                   AND stock_art.artikel_status !='CLO' 
                    and (  (  stock_art.vorbest_xd_id in ("""+  filterEnty.ordNoInCondition +""") )      or 
                         stock_art.bestell_nr in ( select  vorbest_xd_id from zb_lief_bestellung a where a.bestell_nr in ( """+ filterEnty.ordNoInCondition+""" )   ) 
                    )
                   
    """.concat(vorbestParams).concat("   ")
  
}
  
  
    def  getAssortArtMoveQrySuppExchange(vorbestParams:String  ) :String =  {
    
    """ union 

            SELECT DISTINCT
                 stock_art.vorbest_art_xd_id,
                 stock_art.vorbest_xd_id,
                 stock_art.art_nr,
                 stock_art.var,
                 stock_art.gebi_nr,
                 stock_art.bestell_menge_letzt,
                 decode(stock_art.ek_preis_eur_letzt,null,stock_art.ek_preis_eur_letzt,0,null,stock_art.ek_preis_eur_letzt),
                 stock_art.verteilte_menge,
                 stock_art.pers_nr_sperr,
                 stock_art.artikel_status,
                 stock_art.ek_preis_eur,
                 stock_art.bestell_menge,
                 stock_art.projektartikel_xd_id,
                 stock.bestell_dat,
                 stock.liefer_dat,
                 stock.lager_lief_nr,
                 case when stock_art.vorbest_xd_id is not null then stock_art.vorbest_xd_id else  stock.bestell_nr end as ordNr4Disp,
                 stock.bestell_status,
                 stock.liefer_dat_letzt,
       			     stock.bestell_nr actualOrdNr,
                 stock_art.mrp,
                 stock_art.ststz,
                 stock_art.hsn,
                 stock_art.cgst,
                 stock_art.sgst,
                 stock_art.igst,
                 stock_art.cess
                
                   FROM
                   zb_bestellung stock,
                   zb_lief_bestellung stock_art,
                   zb_projekte_vl_xd proj_vl,
                   zb_vl vl,
                   zb_projekte_xd proj,
                   zb_eksg_xd eksg
                   WHERE
                   stock.bestell_typ = '""" + RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS + """'
                   AND stock.tid = stock_art.tid
                   AND stock.projekt_vl_xd_id = proj_vl.projekt_vl_xd_id
                   AND vl.vl_id = proj_vl.vl_id
                   AND proj.projekt_xd_id = proj_vl.projekt_xd_id
                   AND proj.eksg_xd_id = eksg.eksg_xd_id 
                   AND stock_art.artikel_status !='CLO' 
                    and (  (  stock_art.vorbest_xd_id in ("""+  filterEnty.ordNoInCondition4StockSupEx +""") )      or 
                         stock_art.bestell_nr in ( select  vorbest_xd_id from zb_lief_bestellung a where a.bestell_nr in ( """+ filterEnty.ordNoInCondition4StockSupEx+""" )   ) 
                    )
                   
    """.concat(vorbestParams).concat("   ")
  
}

  
 val getPreOrdUpdDataForSelSuplrOrdByQry  = """ ) order by ordNr4Disp """
  
  /**  Get Pre Order Articles Query */

  def preOrderArticlesQry(orderNumber: String): String = {
    val preOrderArtilces = """ SELECT DISTINCT stock.vorbest_xd_id,
    	 											stock.liefer_dat,
    	 											stock.lager_lief_nr,
    	 											stock.projekt_vl_xd_id,
    												stock.bestell_nr,
    	 											stock.lief_nr,
    	 											stock.bestell_dat,
    	 											proj.projekt_xd_id,
    	 											stock.bestell_status,
    	 											vl.hier_lfd,
    	 											stock_art.vorbest_art_xd_id,
    	 											stock_art.art_nr,
    	 											stock_art.var,
    	 											stock_art.gebi_nr,
    	 											stock_art.bestell_menge_letzt, 
    	 											stock_art.ek_preis_eur_letzt, 
    	 											stock_art.verteilte_menge, 
    	 											stock_art.pers_nr_sperr, 
    	 											stock_art.artikel_status, 
    	 											stock_art.ek_preis_eur, 
    	 											stock_art.bestell_menge, 
    	 											stock_art.projektartikel_xd_id,
    	 											proj.zeitr_von, 
    	 											proj.zeitr_bis, 
    												proj.status, 
    	 											proj.kz_feiertag_pruefung, 
    	 											proj.projekt_name, 
    	 											proj.kz_sortiment_typ, 
    	 											eksg.eksg_xd_id, 
			 										  eksg.eksg,
                            stock_art.mrp, 
                            stock_art.ststz,
                            stock_art.hsn,
                            stock_art.cgst,
                            stock_art.sgst,
                            stock_art.igst,
                            stock_art.cess,
                            stock.LIEFER_DAT_LETZT
		    	 								FROM zb_bestellung stock, 
      												zb_lief_bestellung stock_art,
      												zb_projekte_vl_xd proj_vl, 
      												zb_vl vl, 
      												zb_projekte_xd proj, 
      												zb_eksg_xd eksg 
    											  WHERE stock.bestell_nr IN (""" + orderNumber + """) 
      												AND stock.projekt_vl_xd_id = proj_vl.projekt_vl_xd_id
     												AND vl.vl_id = proj_vl.vl_id 
      												AND proj.projekt_xd_id = proj_vl.projekt_xd_id
      												AND proj.eksg_xd_id = eksg.eksg_xd_id
      												AND stock.tid = stock_art.tid
      												AND NVL(stock_art.artikel_status,'NEW') !='CLO'
      												AND stock.bestell_typ = ?
      												ORDER BY stock.bestell_nr """
    preOrderArtilces

  }

  val insertPreOrderQuery = """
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
    					--,markt_best_lief_xd_id
    					)  
    					values (
		    					?  --TID_seqid
		    				   ,?  --orderno
		                       ,?  --order type'STOC'
		    				   ,?  --orderdate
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
		    				   --,?  --markt_best_lief_xd_id_seqid
    				         )
                        """

  val preOrdArticleQuery = """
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
    					--markt_best_lief_xd_id	
  						--markt_best_lief_art_xd_id
  						)
  						values
  							(
  							?	---TID_seqid
  					 		,?	---orderno
  							,?	---'STOC'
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
  						--	,?	---markt_best_lief_xd_id_seqid
  						--	,?	---markt_best_lief_art_xd_id_seqid  						
  					  )
  		"""

  val preOrderQry = """SELECT DISTINCT
						 stock.vorbest_xd_id,
						 stock.bestell_nr,
      					 stock.bestell_dat,
						 stock.liefer_dat,
      					 stock.bestell_status,
						 stock.lief_nr,
						 stock.lager_lief_nr,
      					 stock.projekt_vl_xd_id,
      					 stock.erst_dat,
      					 stock.erst_pers_nr,
      					 stock.letz_aend_dat,
      					 stock.aend_pers_nr,
      					 stock.kommentar
						 FROM zb_bestellung stock
				   WHERE  
						 stock.stock.vorbest_xd_id = ?
						 AND stock.bestell_typ = ? 
						 AND ROWNUM = 1"""

  val preOrderArtQry = """SELECT DISTINCT stock_art.vorbest_art_xd_id,
    	 									 stock_art.vorbest_xd_id,
    	 									 stock_art.projektartikel_xd_id,
    	 									 stock_art.bestell_menge,
    	 									 stock_art.liefer_menge,
    	 									 stock_art.verteilte_menge,
    	 									 stock_art.ek_preis_eur,
    	 									 stock_art.bestell_menge_letzt,
    	 									 stock_art.ek_preis_eur_letzt,
    	 									 stock_art.pers_nr_sperr,
    	 									 stock_art.artikel_status,
    	 									 stock.vorbest_xd_id,
    	 									 stock.projekt_vl_xd_id,
    	 									 stock.bestell_nr,
    	 									 stock.bestell_dat,
    	 									 stock.liefer_dat,
    	 									 stock.lief_nr,
    	 									 stock.lager_lief_nr,
    	 									 stock.bestell_status,
    	 									 stock.kommentar,
    	 									 stock.erst_dat,
    	 									 stock.erst_pers_nr,
    	 									 stock.letz_aend_dat,
    	 									 stock.aend_pers_nr,
    	 									 stock_art.erst_dat,
    	 									 stock_art.erst_pers_nr,
    	 									 stock_art.letz_aend_dat,
    	 									 stock_art.aend_pers_nr
    	 								FROM zb_lief_bestellung stock_art, 
       										 zb_bestellung stock
    	 								WHERE stock_art.vorbest_art_xd_id = ?
    	 									AND stock_art.bestell_typ = ?
    	 									AND stock.bestell_typ = ?
    	 									AND stock_art.tid = stock.tid
    	 									AND ROWNUM = 1"""

  val preOrderDisbQry = """ SELECT distributionOrder.lager_lief_nr,  
		  							stockOrder.bestell_nr,  
		  							projectArticle.art_nr,  
		  							projectArticle.var,  
		  							projectArticle.gebi_nr,  
		  							SUM( NVL(distributionArticle.akt_menge_1, 0) + NVL(distributionArticle.akt_menge_2, 0) + NVL(distributionArticle.akt_menge_3, 0) + NVL(distributionArticle.akt_menge_4, 0) ),  
		  							stockArticle.ek_preis_eur,  
		  							distributionArticle.letzte_ges_menge,  
		  							stockOrder.lief_nr,  
		  							distributionOrder.bestell_dat,  
		  							store.bname,  
		  							store.bkz,  
		  							NVL(supplier.lief_match_name, ''),  
		  							distributionArticle.status,
    								distributionOrder.liefer_dat,
    								distributionOrder.liefer_dat_letzt
		  						FROM  
		  							zb_rt_bkz2_view store,  
		  							zb_lieferant_short_view supplier,  
		  							zb_bestellung distributionOrder,  
		  							zb_bkz_verteilung distributionArticle,  
		  							zb_bestellung stockOrder,  
		  							zb_lief_bestellung stockArticle,  		
		  							zb_projektartikel_xd projectArticle,  
		  							zb_projekte_xd project,  
		  							zb_eksg_xd eksg  
		  						WHERE  distributionOrder.tid = distributionArticle.tid  
		  							AND stockOrder.tid = stockArticle.tid 
    	  							AND stockOrder.bestell_typ = '""" + RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS + """' 
		  							AND stockArticle.tid = distributionArticle.tid_lief  
		  							AND stockArticle.projektartikel_xd_id = distributionArticle.projektartikel_xd_id   
		  							AND projectArticle.projektartikel_xd_id = distributionArticle.projektartikel_xd_id  
		  							AND eksg.eksg_xd_id = project.eksg_xd_id  
		  							AND project.projekt_xd_id = projectArticle.projekt_xd_id  
		  							AND store.hier_lfd = distributionOrder.hier_lfd  
		  							AND TRUNC(distributionOrder.bestell_dat) BETWEEN store.gueltig_ab AND store.gueltig_bis  
		  							AND supplier.lief_nr = stockOrder.lief_nr  
		  							AND TRUNC(distributionOrder.bestell_dat) BETWEEN supplier.gueltig_ab AND supplier.gueltig_bis  
		  							AND TRUNC(distributionOrder.bestell_dat) BETWEEN supplier.eksg_gueltig_ab AND supplier.eksg_gueltig_bis  
		  							AND eksg.eksg = ?  
		  							AND (( distributionArticle.akt_menge_1 + distributionArticle.akt_menge_2 + distributionArticle.akt_menge_3 + distributionArticle.akt_menge_4 ) > 0 OR distributionArticle.letzte_ges_menge > 0 OR distributionArticle.status='PRE_DEL' )
		  				"""

  //IM20990896 - PROBLEM TICKET - PL MCC Stock orders are not exported to MDLS
  val updatePreOrderQry = """ update zb_bestellung
    								set bestell_status=?,
    								bestell_dat= ?,
    								aend_pers_nr= ? , 
    								letz_aend_dat= sysdate 
    								where bestell_nr = ? """
  val updatePreOrdArtStatusQry = """ update zb_lief_bestellung 
    									set artikel_status=?, 
    									aend_pers_nr = ?, 
    									letz_aend_dat= sysdate 
    							where  projektartikel_xd_id = ? 
    							and bestell_nr = ? 
    							and NVL(artikel_status,'NEW') <> 'EXP' """

  val updateProjStatus = """  UPDATE zb_projekte_xd 
    								SET status = ?, 
    								aend_pers_nr= ? , 
    								letz_aend_dat= sysdate  
    							where projekt_xd_id = ? """

  def deletePreOrd(ordType: String) = """ DELETE FROM zb_bestellung stock WHERE stock.vorbest_xd_id = ? AND stock.bestell_typ =  (""" + ordType + """)	"""
  def deletePreOrdArticle(ordType: String) = """ DELETE FROM zb_lief_bestellung stockarticle WHERE stockarticle.vorbest_art_xd_id = ? AND stockarticle.bestell_typ =  (""" + ordType + """)	"""
}//end of SCPreOrdGlue