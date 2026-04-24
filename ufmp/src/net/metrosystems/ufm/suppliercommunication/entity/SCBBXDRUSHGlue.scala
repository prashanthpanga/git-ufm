package net.metrosystems.ufm.suppliercommunication.entity

import java.sql.{ PreparedStatement, SQLException, Connection, CallableStatement, ResultSet, Types }
import java.math.{ BigDecimal => JBigDecimal, BigInteger => JBigInteger }
import net.metrosystems.base.web.{ RootApp, RootAppConstants }
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import java.util.Date
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.generalparameter.entity.SteeringParamEntity
import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
import scala.collection.mutable.HashSet
import net.metrosystems.ufm.suppliercommunication.email.Message
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootAppConstants.STATUS_ILAND
import net.metrosystems.base.web.RootAppConstants.STATUS_MLAND
import net.metrosystems.base.web.RootAppConstants.RUST_TYP
import net.metrosystems.base.web.RootAppConstants.RUSU_TYP
import net.metrosystems.base.web.RootAppConstants.STATUS_NEW
import net.metrosystems.base.web.RootAppConstants.STATUS_NOTIFIED
import net.metrosystems.base.web.RootAppConstants.MLAND_TYP_UI
import net.metrosystems.base.web.RootAppConstants.ISLAND_TYP_UI
import net.metrosystems.base.web.RootAppConstants.BBSU_TYP
import net.metrosystems.base.web.RootAppConstants.RUSU_TYP
import net.metrosystems.base.web.RootAppConstants.FAX_STATUS
import java.text.SimpleDateFormat
import java.math.BigInteger
import java.sql.PreparedStatement
import java.sql.Statement
import scala.collection.JavaConversions._
import scala.collection.mutable.HashMap

@serializable
class SCBBXDRUSHGlue(filterEnty: SCFilterEntity) extends DBGlue[SCEntity] {

  log.debug("call to Supplier Communication SCBBXDRUSHGlue Glue")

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

  val scHelperGlue = getSCHelperGlue
  def getSCHelperGlue = new SCHelperGlue(filterEnty)
  def predOrdGlue = new SCPreOrdGlue(filterEnty)
  lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()

  /**Update order status for BBXD orders*/
  
  def setOrderStatusForSupplierNumber(newStatus: String, oldStatus: String, includeNullQuantities: Boolean, con: Connection, orderIdList:List[Long]) {
    log.info("setOrderStatusForSupplierNumberNew called..")
    var pstmt: PreparedStatement = null
    try {
      //val ordNums = getOrdNumsToUpdBBXDStatusNew(supEntity: SCEntity, newStatus, oldStatus, includeNullQuantities, con)
      /*val findBBXDOrdNumQry = getBBXDOrdNumQueryNew + getStoreGroupIdQry(filterEnty) + getBBXDOrdNumInConditionQueryNew(oldStatus, newStatus, includeNullQuantities)
      val updStatusQry = updateBBXDStatusQueryNew(findBBXDOrdNumQry)*/
        pstmt = con.prepareStatement(updateNotifyQuery)
        log.debug("UpdOrdStatus for supplier In ZB_BestellungQuery" + updateNotifyQuery)
      orderIdList.foreach(orderId => {
        pstmt.setString(1, newStatus) // new Status
        pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setLong(3, orderId) // order id
        pstmt.addBatch()
      })
        pstmt.executeBatch()
      
        
    } catch {
      case sqlE: SQLException => {
        log.error("setOrderStatusForSupplierNumberNew() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("setOrderStatusForSupplierNumberNew() operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    }
  } // End of setOrderStatusForSupplierNumber

  /** This method is used to get BBXD order numbers to update status*/

  def getOrdNumsToUpdBBXDStatusNew(supEntity: SCEntity, newStatus: String, oldStatus: String, includeNullQuantities: Boolean, con: Connection): String = {
    var OrdNums = new String()
    var pstmt: PreparedStatement = null
    val findBBXDOrdNumQry = getBBXDOrdNumQueryNew + getStoreGroupIdQry(filterEnty) + getBBXDOrdNumInConditionQueryNew(oldStatus, newStatus, includeNullQuantities)
    try {
      pstmt = con.prepareStatement(findBBXDOrdNumQry)
      log.debug(" getOrdNumsToUpdBBXDStatusNew : " + findBBXDOrdNumQry)

      pstmt.setDate(1, DateUtil.toSqlDate(filterEnty.deliveryDate)) // Delivery date
      pstmt.setInt(2, filterEnty.cutoffTime) // cut-off time
      pstmt.setLong(3, supEntity.supNo) // supplier number
      pstmt.setLong(4, filterEnty.projectID) // projectId
      pstmt.setInt(5, filterEnty.slHierNo) // SLHierLfd
      pstmt.setDate(6, DateUtil.toSqlDate(filterEnty.ordDate)) // Order date
      pstmt.setString(7, RootAppConstants.ORDER_TYPE_BBXD_SUPPLIER_ORDER_STRING_UFMPLUS) // ordertype
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        OrdNums += (rs.getString("ordNum") + ",")
      }
      if (OrdNums.size > 0) OrdNums = OrdNums.dropRight(1)
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdNumsToUpdBBXDStatusNew() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrdNumsToUpdBBXDStatusNew() operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try

    OrdNums
  }

  /**To Update status of RUSH/PreOrdDist order to EXP*/
  
  def setOMRushOrderStatusForSupplierNo(supEntity: SCEntity, newStatus: String, oldStatus: String, includeNullQuantities: Boolean, orderType: Int, con: Connection, orderIdList: ListBuffer[Long]): Unit = {
    var pstmt: PreparedStatement = null
    try {

      if(!orderIdList.isEmpty)setOrderStatus1(filterEnty, newStatus, oldStatus, 1, includeNullQuantities, con, HashMap(supEntity -> orderIdList.toList))
    } catch {
      case sqlE: SQLException => {
        log.error("setOMOrderStatusForSupplierNumber() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("setOMOrderStatusForSupplierNumber() operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally

  } // end of setOMOrderStatusForSupplierNumber

  /**To Update status of OMOrder order to EXP*/
  def updateOMOrderEXPStatus(supEntity: SCEntity, orderType: Int, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val updOMOrderEXPStatusQuery = updateOMOrderEXPStatusQuery + updateOMOrderEXPStatusInConQry(filterEnty.deliveryDate, filterEnty.puar, filterEnty.dcNo, supEntity.supNo).toString
    try {
      pstmt = con.prepareStatement(updOMOrderEXPStatusQuery)
      log.debug(" updOMOrderEXPStatusQuery : " + updOMOrderEXPStatusQuery)

      pstmt.setString(1, RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED) // update status
      pstmt.setString(2, RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED) // update status
      pstmt.setString(3, RootAppConstants.ORDER_TYPE_RUSH_SUPPLIER_ORDER_STRING_UFMPLUS) // order type
      pstmt.setDate(4, DateUtil.toSqlDate(filterEnty.ordDate)) // Order date
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updateOMOrderEXPStatus() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateOMOrderEXPStatus() operation is failed")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } // end of updateOMOrderEXPStatus

  /** Find ord nums to Update status of RUSH type */
  def getOrdNumsToUpdRUSHStatus(supEntity: SCEntity, newStatus: String, oldStatus: String, includeNullQuantities: Boolean, con: Connection): String = {
    var OrdNums = new String()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    val findRUSHOrdNumQry = getOrdNumsToUpdRUSHQuery + getOrdNumsToUpdRUSHStatusInCondQuery(oldStatus, newStatus, includeNullQuantities).toString
    try {
      pstmt = con.prepareStatement(findRUSHOrdNumQry)
      log.debug(" findRUSHOrdNumQry : " + findRUSHOrdNumQry)

      pstmt.setDate(1, DateUtil.toSqlDate(filterEnty.ordDate)) // Order date
      pstmt.setLong(2, supEntity.supNo) // supplier number
      pstmt.setString(3, RootAppConstants.ORDER_TYPE_RUSH_SUPPLIER_ORDER_STRING_UFMPLUS) // ordertype
      pstmt.setString(4, RootAppConstants.ORDER_TYPE_RUSH_STORE_ORDER_STRING_UFMPLUS) // ordertype
      rs = pstmt.executeQuery()
      while (rs.next()) {
        OrdNums += (rs.getString("ordNum") + ",")
      }
      if (OrdNums.size > 0) OrdNums = OrdNums.dropRight(1)
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdNumsToUpdRUSHStatus() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrdNumsToUpdRUSHStatus() operation is failed")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of finally

    OrdNums
  } // end of getOrdNumsToUpdRUSHStatus

  

  /**  Get The Update OrderPool RUSH Order of SCBBXDRUSHGlue*/
  def updateOrderpoolRUSH(puar: Int, slHierarchyNumber: Int, ordDate: Date, delDate: Date, supNo: Long,
    dcNo: Int, con: Connection) {
    try {
      exportControl(0, slHierarchyNumber, puar, supNo, dcNo, ordDate, delDate,
        Integer.valueOf(0), RootAppConstants.IF_153_STOREORDER_RUSH.intValue(), con);
    } catch {
      case e: Exception => {
        log.error("updateOrderpoolRUSH() has failed")
        throw e
      }

    }
  }

  /**Get Find BBXDRUSHUpdate Data For SelSupp of SCBBXDRUSHGlue*/

  def findBBXDRUSHUpdDataForSelSupp(forDistributionCenter: Boolean, reqSuppName: Boolean, supNrs: String, updMode: String, country: String, con: Connection, isFromVTO:Boolean= false) = {

    val resultOrdArtList = ListBuffer[OrderArticleEntity]()

    if (filterEnty.ordType == RootAppConstants.BBXD_TYP_UPDT || filterEnty.ordType == RootAppConstants.RUSH_TYP_UPDT) {
      try {
        val ordArtList = findBBXDRUSHUpdOrdArtList(forDistributionCenter, reqSuppName, supNrs, updMode, country, con, isFromVTO )
        val ordArtQtyList = findOrderArtQtyList(forDistributionCenter, supNrs, updMode, con)
        ordArtList.foreach(ele => {

          var sumofNewQty = JBigDecimal.ZERO
          var sumofOldQty = JBigDecimal.ZERO
          ordArtQtyList.foreach(qtyEnty => {
            if(!(ele.orderStatus == RootAppConstants.STATUS_DAT_UPD && qtyEnty.isDelDayUpdOldRecord)){
            forDistributionCenter match {
              case true => {
                if (qtyEnty.avg == ele.avg && qtyEnty.orderNumber == ele.orderNumber && qtyEnty.storeNumber == ele.storeNumber) {

                  if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("QU_UPD")) { ele.setArtStatus("UPDATED"); ele.status_=(qtyEnty.artStatus)}
                  else if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("ADD")){ele.setArtStatus("ADDED"); ele.status_=(qtyEnty.artStatus)}
                  else if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("PRE_DEL")) {ele.setArtStatus("DELETED"); ele.status_=(qtyEnty.artStatus)}
                  else if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("PR_UPD")) {ele.setArtStatus("PR_UPD"); ele.status_=(qtyEnty.artStatus)}
                  else if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("PR_QU_UPD")){ ele.setArtStatus("PR_QU_UPD"); ele.status_=(qtyEnty.artStatus)}
                  else if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("DEL")) {ele.setArtStatus("DELETED"); ele.status_=(qtyEnty.artStatus)}
                  sumofNewQty = sumofNewQty.add(qtyEnty.actualQuantity)
                  if (qtyEnty.oldQuantity != null) sumofOldQty = sumofOldQty.add(qtyEnty.oldQuantity)
                }
              }
              case false => {
                if (qtyEnty.avg == ele.avg && qtyEnty.orderNumber == ele.orderNumber) {

                  if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("QU_UPD")){ ele.setArtStatus("UPDATED"); ele.status_=(qtyEnty.artStatus)}
                  else if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("ADD")){ ele.setArtStatus("ADDED"); ele.status_=(qtyEnty.artStatus)}
                  else if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("PRE_DEL")){ ele.setArtStatus("DELETED"); ele.status_=(qtyEnty.artStatus)}
                  else if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("PR_UPD")){ ele.setArtStatus("PR_UPD"); ele.status_=(qtyEnty.artStatus)}
                  else if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("PR_QU_UPD")){ ele.setArtStatus("PR_QU_UPD"); ele.status_=(qtyEnty.artStatus)}
                  else if (qtyEnty.artStatus != null && qtyEnty.artStatus.equalsIgnoreCase("DEL")) {ele.setArtStatus("DELETED"); ele.status_=(qtyEnty.artStatus)}
                  sumofNewQty = sumofNewQty.add(qtyEnty.actualQuantity)
                  if (qtyEnty.oldQuantity != null) sumofOldQty = sumofOldQty.add(qtyEnty.oldQuantity)
                }
              }
            }
            }

          })
          ele.setActualQuantity(sumofNewQty)
          if (sumofOldQty.compareTo(JBigDecimal.ZERO) != 0) ele.setOldQuantity(sumofOldQty)
          resultOrdArtList.+=(ele)
        })
        if (resultOrdArtList == null || resultOrdArtList.isEmpty) {
        }
      } catch {
        case sqlE: SQLException => {
          log.error("findBBXDRUSHUpdDataForSelSupp() SQL operation is failed")
          throw sqlE
        }
        case e: Throwable => {
          log.error("findBBXDRUSHUpdDataForSelSupp() operation is failed")
          throw e
        }
      }
    }
    resultOrdArtList
  } //end of findBBXDRUSHUpdDataForSelSupp

  /**Find BBXDRUSHUpdate Order Article List of SCBBXDRUSHGlue*/

  def findBBXDRUSHUpdOrdArtList(forDistributionCenter: Boolean, reqSuppName: Boolean, supNrs: String, updMode: String, country: String, con: Connection, isFromVTO:Boolean = false) = {

    
    var resultList = ListBuffer[OrderArticleEntity]()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    val findBBXDRUSHUpdDataForSelSuppQry = findBBXDRUSHUpdDataForSelSuppQuery(forDistributionCenter, reqSuppName) + findBBXDRUSHUpdDataForSelSuppWhereClauseQry(forDistributionCenter, reqSuppName, supNrs, updMode, isFromVTO).toString()
    try {
      pstmt = con.prepareStatement(findBBXDRUSHUpdDataForSelSuppQry)
      log.debug(" findBBXDRUSHUpdDataForSelSuppQry : " + findBBXDRUSHUpdDataForSelSuppQry)
      pstmt.setInt(1, filterEnty.slHierNo) // SLHierLfd
      pstmt.setInt(2, filterEnty.puar) // puar
      rs = pstmt.executeQuery()

      while (rs.next()) {
        val entity = OrderArticleEntity()
        entity.country_=(country)
        entity.newText_=("")
        entity.orderStatus_=(rs.getString("ordStatus"))
        entity.articleNumber_=(rs.getInt("artNr"))
        entity.variantNumber_=(rs.getInt("var"))
        entity.bundleNumber_=(rs.getInt("gebi"))
        entity.orderNumber_=(rs.getBigDecimal("ordNr"))
        entity.dcNumber_=(rs.getInt("dcNr"))
        entity.supplierNumber_=(rs.getInt("supNr"))
        entity.orderDate_=(DateUtil.toUtilDate(rs.getDate("ordDay")))
        entity.deliveryDate_=(DateUtil.toUtilDate(rs.getDate("delDay"))) 
        if(rs.getDate("oldDelDay") != null)entity.oldDeliveryDate_=(DateUtil.toUtilDate(rs.getDate("oldDelDay")))
        entity.actualBuyingPrice_=(rs.getBigDecimal("price"))
        entity.oldBuyingPrice_=(rs.getBigDecimal("lastPrice"))
        entity.puar_=(new java.math.BigInteger(filterEnty.puar.toString))
        entity.slHierarchyNumber_=(new java.math.BigInteger(filterEnty.slHierNo.toString))
         entity.MRPPrice=(rs.getBigDecimal("mrp"))
        entity.VAT=(rs.getBigDecimal("ststz"))
        val hsn=rs.getString("hsn")
          if(hsn !=null && hsn.length > 4)
          entity.HSN=hsn.substring(0,4)
          else
            entity.HSN=hsn
        entity.SGST=(rs.getBigDecimal("sgst"))
        entity.CGST=(rs.getBigDecimal("cgst"))
        entity.IGST=(rs.getBigDecimal("igst"))
        entity.CESS=(rs.getBigDecimal("cess"))
        if (reqSuppName == true) entity.supplierName_=(rs.getString("supName"))
        if (forDistributionCenter == true) {
          entity.storeNumber_=(new java.math.BigInteger(rs.getString("strNr")))
          entity.storeName_=(rs.getString("strName"))
        }
        if(filterEnty.ordType.equals(RootAppConstants.RUSH_TYP_UPDT) || filterEnty.ordType.equals(RootAppConstants.BBXD_TYP_UPDT)){
		filterEnty.dcDeldateForDcMap.contains(entity.orderNumber.intValue()) match  {
          case true => 
          case false => filterEnty.dcDeldateForDcMap.+=(entity.orderNumber.intValue()-> SCCommonUtil.calLeadtimeCorrDelDateForDC(entity.dcNumber, entity.orderDate, entity.deliveryDate))
        }
        }
        else if(filterEnty.ordType.equals(RootAppConstants.RUSH_TYP)&&(filterEnty.parentView.equals( RootAppConstants.FILE_UPLOAD_RUSH_ORDER))){          
         if(filterEnty.DelDateDC!=null)
          filterEnty.dcDeldateForDcMap.+=(entity.orderNumber.intValue()-> filterEnty.DelDateDC)
          else
          filterEnty.dcDeldateForDcMap.+=(entity.orderNumber.intValue()-> SCCommonUtil.calLeadtimeCorrDelDateForDC(entity.dcNumber, entity.orderDate, entity.deliveryDate))
        }else{
          filterEnty.dcDeldateForDcMap.contains(entity.dcNumber) match  {
          case true => 
          case false => filterEnty.dcDeldateForDcMap.+=(entity.dcNumber -> SCCommonUtil.calLeadtimeCorrDelDateForDC(entity.dcNumber, entity.orderDate, entity.deliveryDate))
        }        
        }
        resultList.+=(entity)
      }
    
      resultList = getSCHelperGlue.findEmptiesForOrderArticles(resultList, null, con)
     resultList =  getSCHelperGlue.findAdditionalOrderArticleData(resultList, JBigInteger.valueOf(supNrs.toLong), 0, false, filterEnty.ordDate, RootApp.vl_HierLfd, null, filterEnty.deliveryDate, (filterEnty.mode.trim() == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY && !filterEnty.isResendOnly ), null, RootAppConstants.BBXD_TYP, con)
     if(filterEnty.ordType == RootAppConstants.RUSH_TYP_UPDT || filterEnty.ordType == RootAppConstants.BBXD_TYP_UPDT){
      filterEnty.dcNos_=(resultList.groupBy (_.dcNumber).keySet.toList.sorted.mkString(","))
     }
    } catch {
      case sqlE: SQLException => {
        log.error("findBBXDRUSHUpdOrdArtList() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("findBBXDRUSHUpdOrdArtList() operation is failed")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of finally
    resultList
  } //end of findBBXDRUSHUpdOrdArtList

  /**Find  Order Article Quantity List of SCBBXDRUSHGlue*/

  def findOrderArtQtyList(forDistributionCenter: Boolean, supNrs: String, updMode: String, con: Connection): ListBuffer[OrderArticleEntity] = {
    val resultQtyList = ListBuffer[OrderArticleEntity]()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    val findOrderArtQtyDataQry = orderArtQtyDataHeadQuery(forDistributionCenter) + orderArtQtyDataWhereClause(forDistributionCenter, supNrs, updMode).toString()
    try {
      pstmt = con.prepareStatement(findOrderArtQtyDataQry)
      log.debug(" findOrderArtQtyDataQry : " + findOrderArtQtyDataQry)
      pstmt.setInt(1, filterEnty.slHierNo) // SLHierLfd
      pstmt.setInt(2, filterEnty.puar) // puar
      rs = pstmt.executeQuery()
      while (rs.next()) {
        val qtyEntity = OrderArticleEntity()
        qtyEntity.artStatus_=(rs.getString("artStatus"))
        qtyEntity.articleNumber_=(rs.getInt("artNr"))
        qtyEntity.variantNumber_=(rs.getInt("var"))
        qtyEntity.bundleNumber_=(rs.getInt("gebi"))
        qtyEntity.actualQuantity_=(rs.getBigDecimal("qty"))
        qtyEntity.oldQuantity_=(rs.getBigDecimal("oldQty"))
        qtyEntity.orderNumber_=(rs.getBigDecimal("ordNum"))
        qtyEntity.isDelDayUpdOldRecord_=(rs.getBoolean("isOldRecord"))
        if (forDistributionCenter == true) qtyEntity.storeNumber_=(new java.math.BigInteger(rs.getString("strNr")))
        resultQtyList.+=(qtyEntity)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("findOrderArtQtyDataQry() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("findOrderArtQtyDataQry() operation is failed")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of finally
    resultQtyList
  } // end of findOrderArtQtyDataQry

  /**
   * Gets the list of BBXD and RUSH Orders data for selected PAXD suppliers
   */

  def getBBXDRUSHOrdDataForSelPAXDSuplr(ordType: Int, suplrNumb: Long, selProjID: Long, ordDate: Date,
    delDate: Date, ordCycle: Long, slHierLfd: Long, country: String, puar: Int, dcNumb: Long, con: Connection): ListBuffer[OrderArticleEntity] = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    
    var ordArtLb = ListBuffer[OrderArticleEntity]()
    var priceOnOrders = false
    var isBUBPShown = false

    try {
      val steerParams = SCCommonUtil.getSteeringAndOrdRptsParams()
      val getBBXDRUSHOrdDataQry = getBBXDRUSHOrdDataForSelPAXDSuplrQry(ordType, suplrNumb, selProjID, ordDate, delDate, ordCycle, slHierLfd, country, puar, dcNumb)
      pStmt = con.prepareStatement(getBBXDRUSHOrdDataQry)
      log.debug("Get BBXD RUSH Order Data for Selected PAXD Supplier Query:\n" + getBBXDRUSHOrdDataQry)
      var index = 1
      pStmt.setDate(index, DateUtil.toSqlDate(ordDate))
      index += 1
      if (ordCycle != 0 && ordCycle.intValue() < 3) {
        pStmt.setLong(index, ordCycle)
        index += 1
      }
      if (selProjID != 0) {
        pStmt.setLong(index, selProjID)
        index += 1
      }
      if (delDate != null) {
        pStmt.setDate(index, DateUtil.toSqlDate(delDate))
        index += 1
      }
      if (puar != 0) {
        pStmt.setInt(index, puar)
        index += 1
      }
      if (dcNumb != 0) {
        pStmt.setLong(index, dcNumb)
        index += 1
      }
      pStmt.setLong(index, suplrNumb)
      index += 1

      ordType match {
        case RootAppConstants.ORD_TYPE_BBXD_ORDER => {
          pStmt.setString(index, RootAppConstants.BBSU_TYP)
          index += 1
          pStmt.setString(index, RootAppConstants.BBST_TYP)
          index += 1
        }
        case RootAppConstants.ORD_TYPE_RUSH_ORDER => {
          pStmt.setString(index, RootAppConstants.RUSU_TYP)
          index += 1
          pStmt.setString(index, RootAppConstants.RUST_TYP)
          index += 1
        }
        case _ => log.debug("Invalid Order Type")
      }
      pStmt.setString(index, RootAppConstants.STAT_STORE_ORD_ART_NEW)
      index += 1
      pStmt.setString(index, RootAppConstants.STAT_STORE_ORD_ART_NEW)
      index += 1

      rs = pStmt.executeQuery()

      if (steerParams.priceOnOrds) {
        val nbpOnOrders = scHelperGlue.findNBPOnOrdersForSuppliers(ListBuffer[JBigInteger](new JBigInteger(suplrNumb.toString)), JBigInteger.valueOf(slHierLfd), ordDate, con)
        val druke_reke = if (nbpOnOrders.get(suplrNumb.toInt) != None) nbpOnOrders.get(suplrNumb.toInt).get else 0
        druke_reke match {
          case 0 => priceOnOrders = false;
          case 1 =>
            priceOnOrders = true; isBUBPShown = true
          case 2 =>
            priceOnOrders = true; isBUBPShown = true
          case 3 => priceOnOrders = true
          case _ =>
        }
      }

      while (rs.next()) {
        val ordArt = new OrderArticleEntity()
        ordArt.dcNumber_=(rs.getInt(1))
        ordArt.orderNumber_=(rs.getBigDecimal(2))
        ordArt.subsysArticleNumber_=(if (rs.getString(3) != null) new JBigInteger(rs.getString(3)) else null)
        ordArt.articleNumber_=(rs.getInt(4))
        ordArt.variantNumber_=(rs.getInt(5))
        ordArt.bundleNumber_=(rs.getInt(6))
        ordArt.actualQuantity_=(rs.getBigDecimal(7))
        ordArt.actualBuyingPrice_=(rs.getBigDecimal(8))
        ordArt.storeHierNo_=(rs.getInt(9))
        ordArt.storeSid_=(rs.getInt(10))
        ordArt.emptyArticle_=(false)
        ordArt.orderDate_=(ordDate)
        ordArt.deliveryDate_=(delDate)
        ordArt.storeName_=(rs.getString(11))
        ordArt.storeNumber_=(rs.getBigDecimal(14).toBigInteger)
        ordArt.storeILNNumber_=(rs.getBigDecimal(12).toBigInteger())
        ordArt.moqDC_=(if (rs.getBigDecimal(12) != null) rs.getBigDecimal(12) else 1.asInstanceOf[JBigDecimal])
        ordArt.multipleDC_=((rs.getBigDecimal(13) != null) match { case true => { rs.getBigDecimal(13).intValue() match { case 0 => false; case 1 => true; case _ => false } }; case false => false })
        ordArt.supplierNumber_=(suplrNumb.toInt)
        ordArt.puar_=(new JBigInteger(puar.toString))
        ordArt.splitType_=(rs.getString("splitType"))
        ordArt.MRPPrice=(rs.getBigDecimal("mrp"))
        ordArt.VAT=(rs.getBigDecimal("ststz"))
        val hsn=rs.getString("hsn")
          if(hsn !=null && hsn.length > 4)
          ordArt.HSN=hsn.substring(0,4)
          else
            ordArt.HSN=hsn
        ordArt.SGST=(rs.getBigDecimal("sgst"))
        ordArt.CGST=(rs.getBigDecimal("cgst"))
        ordArt.IGST=(rs.getBigDecimal("igst"))
        ordArt.CESS=(rs.getBigDecimal("cess"))
        ordArt.orderID=(rs.getLong("tid"))
        //PAXD
        ordArt.setPaxd(true)
        
        if (priceOnOrders && isBUBPShown) ordArt.setActualBuyingPrice(rs.getBigDecimal(8))
        if(filterEnty.ordType.equals(RootAppConstants.RUSH_TYP_UPDT) || filterEnty.ordType.equals(RootAppConstants.BBXD_TYP_UPDT)){
    filterEnty.dcDeldateForDcMap.contains(ordArt.orderNumber.intValue()) match  {
          case true => 
          case false => filterEnty.dcDeldateForDcMap.+=(ordArt.orderNumber.intValue()-> SCCommonUtil.calLeadtimeCorrDelDateForDC(ordArt.dcNumber, ordArt.orderDate, ordArt.deliveryDate))
        }
        }else if(filterEnty.ordType.equals(RootAppConstants.RUSH_TYP)&&(filterEnty.parentView.equals( RootAppConstants.FILE_UPLOAD_RUSH_ORDER))){
          
          if(filterEnty.DelDateDC!=null)
          filterEnty.dcDeldateForDcMap.+=(ordArt.orderNumber.intValue()-> filterEnty.DelDateDC)
          else 
            filterEnty.dcDeldateForDcMap.+=(ordArt.orderNumber.intValue()-> SCCommonUtil.calLeadtimeCorrDelDateForDC(ordArt.dcNumber, ordArt.orderDate, ordArt.deliveryDate))
        }else{
          filterEnty.dcDeldateForDcMap.contains(ordArt.dcNumber) match  {
          case true => 
          case false => filterEnty.dcDeldateForDcMap.+=(ordArt.dcNumber -> SCCommonUtil.calLeadtimeCorrDelDateForDC(ordArt.dcNumber, ordArt.orderDate, ordArt.deliveryDate))
        }        
        }
        ordArtLb.+=(ordArt)
      }
    val orderType = ordType match {
        case RootAppConstants.ORD_TYPE_BBXD_ORDER => { RootAppConstants.BBXD_TYP
        }
        case RootAppConstants.ORD_TYPE_RUSH_ORDER => { RootAppConstants.RUSH_TYP
        }
        case _ => ""
      }
        
       ordArtLb = scHelperGlue.findEmptiesForOrderArticles(ordArtLb, null, con)
        ordArtLb = scHelperGlue.findAdditionalOrderArticleData(ordArtLb, JBigInteger.valueOf(suplrNumb), 0, false, filterEnty.ordDate, RootApp.vl_HierLfd, null, filterEnty.deliveryDate, false, null, orderType, con)
 
 
    } catch {
      case e: Exception => {

        log.error("GetBBXDRUSHOrdDataForSelPAXDSuplr has Failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    /* set the store category name */
    setGrName(ordArtLb, con, ordType)
    ordArtLb
  } // end of getBBXDRUSHOrdDataForSelPAXDSuplr

  /* set the store category name */
  private def setGrName(ordArtLb: ListBuffer[OrderArticleEntity], con: Connection, ordType: Int): Unit = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var pStmt4isSplitAss: PreparedStatement = null
    var rsIsSplit: java.sql.ResultSet = null

    try {
      pStmt = con.prepareStatement(qry4GrName)
      log.debug("qry4GrName=> " + qry4GrName)

      pStmt4isSplitAss = con.prepareStatement(qry4IsSplitAssortment)
      log.debug("qry4IsSplitAssortment=> " + qry4IsSplitAssortment)

      ordArtLb.foreach(ele => {
        ele.splitType match {
          case ISLAND_TYP_UI => {
            pStmt.setBigDecimal(1, ele.orderNumber)
            rs = pStmt.executeQuery()
            while (rs.next()) {
              ele.splitType_=("Split " + rs.getString("grName")) // QC23477
            } // end of while 
          }
          case MLAND_TYP_UI => {
            ordType match {
              case RootAppConstants.ORD_TYPE_BBXD_ORDER => {
                pStmt4isSplitAss.setBigDecimal(1, ele.orderNumber)
                rsIsSplit = pStmt4isSplitAss.executeQuery()
                while (rsIsSplit.next()) {
                  if (rsIsSplit.getBoolean("isSplit")) ele.splitType_=(RootAppConstants.SPLIT_BASIC) else ele.splitType_=("")
                } // end of while 
              }
              case RootAppConstants.ORD_TYPE_RUSH_ORDER => ele.splitType_=(RootAppConstants.SPLIT_BASIC)
              case _ => log.debug("Invalid Order Type")
            }
          }
          case _ => /*nothing to do */
        } // end of match 
      })
    } catch {
      case e: Exception => {
        log.error("setGrName has Failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (pStmt4isSplitAss != null) pStmt4isSplitAss.close()
      if (rsIsSplit != null) rsIsSplit.close()
    } // end of finally

  } // end of setGrName  

  /**Get the NBP On Orders For Suppliers of SCBBXDRUSHGlue*/
  def getNBPOnOrdsForSuplrs(con: Connection, slHierLfd: Long, ordDate: Date, suplrNumb: Long) = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var index = 1
    var supNo_nbp = (int2long(0), true)
    try {
      pStmt = con.prepareStatement(getDbLinkMDQuery(slHierLfd, ordDate))
      pStmt.setLong(1, slHierLfd)
      pStmt.setDate(2, DateUtil.toSqlDate(ordDate))
      rs = pStmt.executeQuery()
      if (rs.next) {
        val dbLink = rs.getString(1)
        pStmt = con.prepareStatement(getNBPOnOrdsForSuplrsQry(rs.getString(1), suplrNumb, slHierLfd, ordDate))
        pStmt.setDate(1, DateUtil.toSqlDate(ordDate))
        pStmt.setLong(2, slHierLfd)
        pStmt.setLong(3, suplrNumb)
        rs = pStmt.executeQuery()
        if (rs.next())
          supNo_nbp = (suplrNumb, rs.getInt(1) match { case 1 => true; case _ => false })
      }
    } catch {
      case e: Exception => {
        log.error("getNBPOnOrdsForSuplrs has Failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } // end of finally
    supNo_nbp
  } // end of getNBPOnOrdsForSuplrs

  /**
   * Gets the list of BBXD and RUSH Orders data for selected suppliers
   */

  def getBBXDRUSHOrdDataForSelSuplr(ordType: Int, suplrNumb: Long, selProjID: Long, ordDate: Date,
    delDate: Date, ordCycle: Long, slHierLfd: Long, country: String, puar: Int, dcNumb: Long, ordNumbsInCond: String, con: Connection): ListBuffer[OrderArticleEntity] = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null  
    var ordArtLb = ListBuffer[OrderArticleEntity]()
    var priceOnOrders = false
    var isBUBPShown = false
    try {
      val steerParams = SCCommonUtil.getSteeringAndOrdRptsParams()
      val getBBXDRUSHOrdDataQry = getBBXDRUSHOrdDataForSelSuplrQry(ordType, suplrNumb, selProjID, ordDate, delDate, ordCycle, slHierLfd, country, puar, dcNumb, ordNumbsInCond)
      pStmt = con.prepareStatement(getBBXDRUSHOrdDataQry)
      log.debug("Get BBXD RUSH Order Data for Selected Supplier Query:\n" + getBBXDRUSHOrdDataQry)
      var index = 1
      pStmt.setDate(index, DateUtil.toSqlDate(ordDate))
      index += 1
      if (ordCycle != 0 && ordCycle.intValue() < 3) {
        pStmt.setLong(index, ordCycle)
        index += 1
      }
      if (selProjID != 0) {
        pStmt.setLong(index, selProjID)
        index += 1
      }
      if (delDate != null) {
        pStmt.setDate(index, DateUtil.toSqlDate(delDate))
        index += 1
      }
     // if (puar != 0) {
     //   pStmt.setInt(index, puar)
     //   index += 1
     // }
      if (dcNumb != 0) {
        pStmt.setLong(index, dcNumb)
        index += 1
      }
      pStmt.setLong(index, suplrNumb)
      index += 1

      ordType match {
        case RootAppConstants.ORD_TYPE_BBXD_ORDER => {
          pStmt.setString(index, RootAppConstants.BBSU_TYP)
          index += 1
         // pStmt.setString(index, RootAppConstants.BBST_TYP)
         // index += 1
        }
        case RootAppConstants.ORD_TYPE_RUSH_ORDER => {
          pStmt.setString(index, RootAppConstants.RUSU_TYP)
          index += 1
         // pStmt.setString(index, RootAppConstants.RUST_TYP)
         // index += 1
        }
        case _ => log.debug("Invalid Order Type")
      }
      pStmt.setString(index, RootAppConstants.STAT_STORE_ORD_ART_NEW)
      index += 1
     //pStmt.setString(index, RootAppConstants.STAT_STORE_ORD_ART_NEW)
     //index += 1

      rs = pStmt.executeQuery()
      if (steerParams.priceOnOrds) {
        val nbpOnOrders = scHelperGlue.findNBPOnOrdersForSuppliers(ListBuffer[JBigInteger](new JBigInteger(suplrNumb.toString)), JBigInteger.valueOf(slHierLfd), ordDate, con)
        val druke_reke = if (nbpOnOrders.get(suplrNumb.toInt) != None) nbpOnOrders.get(suplrNumb.toInt).get else 0
        druke_reke match {
          case 0 => priceOnOrders = false;
          case 1 =>
            priceOnOrders = true; isBUBPShown = true
          case 2 =>
            priceOnOrders = true; isBUBPShown = true
          case 3 => priceOnOrders = true
          case _ =>
        }
      }
      while (rs.next()) {
        val ordArt = OrderArticleEntity()
        ordArt.dcNumber_=(rs.getInt(1))
        ordArt.orderNumber_=(rs.getBigDecimal(2))
        ordArt.articleNumber_=(rs.getInt(3))
        ordArt.variantNumber_=(rs.getInt(4))
        ordArt.bundleNumber_=(rs.getInt(5))
        ordArt.actualQuantity_=(rs.getBigDecimal(6))
        ordArt.emptyArticle_=(false)
        ordArt.orderDate_=(ordDate)
        ordArt.deliveryDate_=(delDate)
        ordArt.supplierNumber_=(suplrNumb.toInt)
        ordArt.puar_=(new JBigInteger(puar.toString))
        /**PO split for Rush order*/
        ordArt.splitType_=(rs.getString(8))
        ordArt.MRPPrice=(rs.getBigDecimal("mrp"))
        ordArt.VAT=(rs.getBigDecimal("ststz"))
        val hsn=rs.getString("hsn")
          if(hsn !=null && hsn.length > 4)
          ordArt.HSN=hsn.substring(0,4)
          else
            ordArt.HSN=hsn
        ordArt.SGST=(rs.getBigDecimal("sgst"))
        ordArt.CGST=(rs.getBigDecimal("cgst"))
        ordArt.IGST=(rs.getBigDecimal("igst"))
        ordArt.CESS=(rs.getBigDecimal("cess"))
        ordArt.orderID=(rs.getLong("tid"))
        
        //Not PAXD
        ordArt.paxd_=(false)
		if(filterEnty.ordType.equals(RootAppConstants.RUSH_TYP_UPDT) || filterEnty.ordType.equals(RootAppConstants.BBXD_TYP_UPDT)){
    filterEnty.dcDeldateForDcMap.contains(ordArt.orderNumber.intValue()) match  {
          case true => 
          case false => filterEnty.dcDeldateForDcMap.+=(ordArt.orderNumber.intValue()-> SCCommonUtil.calLeadtimeCorrDelDateForDC(ordArt.dcNumber, ordArt.orderDate, ordArt.deliveryDate))
        }
        }else if(filterEnty.ordType.equals(RootAppConstants.RUSH_TYP)&&filterEnty.parentView.equals(RootAppConstants.FILE_UPLOAD_RUSH_ORDER)){
         if(filterEnty.DelDateDC!=null)
          filterEnty.dcDeldateForDcMap.+=(ordArt.orderNumber.intValue()-> filterEnty.DelDateDC)
          else
            filterEnty.dcDeldateForDcMap.+=(ordArt.orderNumber.intValue()-> SCCommonUtil.calLeadtimeCorrDelDateForDC(ordArt.dcNumber, ordArt.orderDate, ordArt.deliveryDate))
          
        }else{
          filterEnty.dcDeldateForDcMap.contains(ordArt.dcNumber) match  {
          case true => 
          case false => filterEnty.dcDeldateForDcMap.+=(ordArt.dcNumber -> SCCommonUtil.calLeadtimeCorrDelDateForDC(ordArt.dcNumber, ordArt.orderDate, ordArt.deliveryDate))
        }        
        }
        if (priceOnOrders && isBUBPShown) ordArt.actualBuyingPrice_=(rs.getBigDecimal(7))
        ordArtLb.+=(ordArt)
		
      }
   val orderType = ordType match {
        case RootAppConstants.ORD_TYPE_BBXD_ORDER => { RootAppConstants.BBXD_TYP
        }
        case RootAppConstants.ORD_TYPE_RUSH_ORDER => { RootAppConstants.RUSH_TYP
        }
        case _ => ""
      }
      ordArtLb = scHelperGlue.findEmptiesForOrderArticles(ordArtLb, null, con)
      ordArtLb = scHelperGlue.findAdditionalOrderArticleData(ordArtLb, JBigInteger.valueOf(suplrNumb),0, false, filterEnty.ordDate, RootApp.vl_HierLfd, null, filterEnty.deliveryDate, false, null, orderType, con) 
    } catch {
      case e: Exception => {
        log.error("GetBBXDRUSHOrdDataForSelSuplr has Failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    /* set the store category name */
    setGrName(ordArtLb, con, ordType)
    ordArtLb
  } // end of GetBBXDRUSHOrdDataForSelSuplr

  /**  Get The Export RUSHOrders of SCBBXDRUSHGlue*/

  def exportRUSHOrders(puar: Int, slHierarchyNumber: Int, ordDate: Date, delDate: Date, supNo: Long,
    dcNo: Int, con: Connection) {
    try {
      exportControl(0, slHierarchyNumber, puar, supNo, dcNo, ordDate, delDate,
        Integer.valueOf(0), RootAppConstants.IF_105_MDLSORDER_RUSH.intValue(), con)
    } catch {
      case e: Exception => {
        log.error("exportRUSHOrders has failed ...")
        throw e
      }

    }
  }

  /** Responds to the button panel export button action */
  def doRUSHExport(con: Connection): String = {
    log.info("Start: RUSH Order Export clicked");
    try {
      val result = exportRUSHOrder(con)
      log.debug("RUSH Order doExport() result:" + result)
      result
    } catch {
      case e: Exception => {
        log.debug("  OMSDCUDGlue() => doExport() for RUSH Orders export failed " ,e)
        throw e
      }
    }
  } //end of doExport

  /**
   * Performs export functionality
   */
  def exportRUSHOrder(con: Connection): String = {
    var stmt: CallableStatement = null

    /** Get the In Memory Article Information */
    try {
      log.debug("Start exportPredOrders ...")

      stmt = con.prepareCall("{? = call ZB150K01.export_105_rush_pred(?,trunc(?))}")		        //1125
      log.debug(" exportPredOrders: procedure  { ? = call ZB150K01.export_105_rush_pred(?,?)} ")
      log.debug("Export a RUSH order with Order day : " + DateUtil.toSqlDate())
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      //set Input parameters
      stmt.setString(2, RootAppConstants.RUST_TYP)
      stmt.setDate(3, DateUtil.toSqlDate())
      // Execute the procedure call 
      stmt.execute();

      val msg = stmt.getString(1)
      msg
    } catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
  } //end of exportRushOrders

  /**  ExportControl of SCBBXDRUSHGlue*/

  def exportControl(projectId: Long, slHierarchyNumber: Int, puar: Int, supNo: Long, dcNo: Int,
    ordDate: Date, delDate: Date, cycle: Int, exportType: Int, con: Connection) {
    var pStmt: PreparedStatement = null
    var pStmt1: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var addExport = true
    val param = if (exportType >= 7) new String(" AND status = 1 ") else new String("")
    val exportControlQuery = getExpContronId + param

    try {
      log.debug("ExportControl" + exportControlQuery)
      pStmt = con.prepareStatement(exportControlQuery)
      pStmt.setDate(1, DateUtil.toSqlDate(delDate))
      pStmt.setDate(2, DateUtil.toSqlDate(ordDate))
      pStmt.setInt(3, exportType)
      pStmt.setInt(4, cycle)
      pStmt.setInt(5, slHierarchyNumber)
      pStmt.setLong(6, projectId)
      pStmt.setInt(7, puar)
      pStmt.setLong(8, supNo)
      pStmt.setInt(9, dcNo)
      rs = pStmt.executeQuery()

      while (rs.next()) {
        if (rs.getObject("ecId") != 0 && addExport) {
          addExport = false
        }
      }
      if (addExport) {

        val ec_Id = getExportControl_id(con)
        pStmt1 = con.prepareStatement(insertExportQuery)
        log.debug("ExportControl" + insertExportQuery)

        pStmt1.setInt(1, ec_Id) // ediD
        pStmt1.setDate(2, DateUtil.toSqlDate(ordDate))
        pStmt1.setDate(3, DateUtil.toSqlDate(delDate))
        pStmt1.setInt(4, RootAppConstants.EXPORTCONTROL_STATUS_PREPARED.intValue())
        pStmt1.setInt(5, cycle)
        pStmt1.setInt(6, puar)
        pStmt1.setInt(7, exportType)
        pStmt1.setInt(8, dcNo)
        pStmt1.setLong(9, supNo)
        pStmt1.setLong(10, projectId)
        pStmt1.setInt(11, slHierarchyNumber)
        pStmt1.setString(12, UFMUtils.trim(filterEnty.userID, 12))
        pStmt1.setString(13, UFMUtils.trim(filterEnty.userID, 12))
        pStmt1.executeUpdate()
      }

    } catch {
      case sql: SQLException => {
        log.error("ExportControl operation failed...")
        throw sql
      }
      case e: Exception => {
        log.error("ExportControl operation failed...")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (pStmt1 != null) pStmt1.close()
      if (rs != null) rs.close()
    }
  } // end of export control

  /** To get new Sequence Id for insert a new record in ZB_T_EXPORT_STEUERUNG_XD_ID table  */

  def getExportControl_id(con: Connection): Int = {
    val pStmt = con.prepareStatement("SELECT HB6_SEQ01.NEXTVAL as ec_Id FROM dual")
    var rs: ResultSet = null
    var ec_id = 0
    try {
      log.debug("getExportControl_id() : " + exportControlSeqIdQry)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        ec_id = rs.getInt("ec_id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getExportControl_id()  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("getExportControl_id()  failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    ec_id
  } //End of getExportControl_id

//  def expPriceUpdPreOrd(con: Connection, ordEntities: ListBuffer[OrderEntity]) = {
//    var rs: ResultSet = null
//    var pStmt: PreparedStatement = null
//    val msgType = "PRICEUPDATE_EXP"
//    try {
//      rs = con.prepareStatement("SELECT MAX(JOB_NR) FROM ZB_T_EXPORT_BPUPD").executeQuery()
//      log.debug("ExpPriceUpdPreOrd" + ordEntities)
//
//      val maxJobNumb = if (rs.next()) (rs.getInt(1) != 0) match { case true => rs.getInt(1) + 1; case false => 1 } else 1
//      // register start of export in message table
//      writeInMsgTable(con, msgType, "Start PreOrder Update Job: " + maxJobNumb.toString, RootAppConstants.PRIORITY_INFO, null)
//      // loop over all given articles
//
//      if (ordEntities != null && ordEntities.size > 0) {
//        ordEntities.foreach(ordEnty => {
//          pStmt = con.prepareStatement("INSERT INTO ZB_T_EXPORT_BPUPD(zb_t_exp_bpupd_id,art_nr,var,ek_gebi_nr,lief_dat,erst_dat,export_dat,lief_nr,best_dat,best_nr,eksg,status,stgrp,job_nr,log_lief_nr,vl_hier_nr) VALUES(?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)")
//          ordEnty._getOrderArticleList.foreach(ordArtEnty => {
//            pStmt.setLong(1, getBPUPDId(con))
//            pStmt.setInt(2, ordArtEnty.articleNumber)
//            pStmt.setInt(3, ordArtEnty.variantNumber)
//            pStmt.setInt(4, ordArtEnty.bundleNumber)
//            pStmt.setDate(5, DateUtil.toSqlDate(ordEnty.deliveryDate))
//            pStmt.setDate(6, DateUtil.toSqlDate(new Date()))
//            pStmt.setTimestamp(7, null)
//            pStmt.setInt(8, ordEnty.supplierNumber)
//            pStmt.setDate(9, DateUtil.toSqlDate(ordEnty.orderDate))
//            pStmt.setBigDecimal(10, new JBigDecimal(ordEnty.preOrderNumber))
//            pStmt.setInt(11, ordEnty.puar.intValue)
//            pStmt.setString(12, "NEW")
//            pStmt.setBigDecimal(13, (ordArtEnty.actualBuyingPrice != null) match { case true => ordArtEnty.actualBuyingPrice; case false => new JBigDecimal(0) })
//            pStmt.setInt(14, maxJobNumb)
//            pStmt.setInt(15, ordEnty.dcNumber)
//            pStmt.setLong(16, ordEnty.slHierarchyNumber.longValue)
//            pStmt.addBatch
//          })
//        })
//        pStmt.executeBatch
//      }
//      //write message into log table
//      writeInMsgTable(con, msgType, "END of PreOrder Update Job: " + maxJobNumb.toString(), RootAppConstants.PRIORITY_INFO, null)
//
//      // put this into the job queue
//      val ordDate = DateUtil.getCutOffDate()
//
//      expControl(con, maxJobNumb.longValue(), new JBigInteger("1111"), 0, 0, 0, ordDate, ordDate, 0, RootAppConstants.IF_PRICEUPDATE)
//
//    } catch {
//      case e: Exception => {
//        log.error("expPriceUpdPreOrd() has Failed")
//        writeInMsgTable(con, msgType, e.getMessage, RootAppConstants.PRIORITY_ERROR, e.getCause.getMessage)
//        throw e
//      }
//    } finally {
//      if (rs != null) rs.close()
//    }
//
//  }

  def getBPUPDId(con: Connection) = {
    var rs: ResultSet = null
    var nextId = int2long(0)
    try {
      rs = con.prepareStatement("select HC5_SEQ01.nextval from dual").executeQuery()
      nextId = if (rs.next()) (rs.getLong(1) != 0) match { case true => rs.getLong(1); case false => int2long(1) } else int2long(1)
    } catch {
      case e: Exception => {
        log.error("",e)
      }
    } finally {
      if (rs != null) rs.close()
    }
    nextId
  }

  def getSteuerungId(con: Connection) = {
    var rs: ResultSet = null
    var nextId = int2long(0)
    val seqIDQry = getSteeringTableSeqIdQry
    log.debug("getSteuerungId Query" + seqIDQry)
    try {
      rs = con.prepareStatement(getSteeringTableSeqIdQry).executeQuery()
      nextId = if (rs.next()) (rs.getLong(1) != 0) match { case true => rs.getLong(1); case false => int2long(1) } else int2long(1)
    } catch {
      case e: Exception => {
        log.error("",e)
      }
    } finally {
      if (rs != null) rs.close()
    }
    nextId
  }

  //Need to Remove
  /* */
  /**  Exported Price for Updated BBXD Order*/ /*

  def expPriceUpdBBXD(con: Connection, ordArtEntities: ListBuffer[OrderArticleEntity]) {
    var rs: ResultSet = null
    var pStmt: PreparedStatement = null
    val msgType = "PRICEUPDATE_EXP"
    try {
      log.debug("ExpPriceUpdBBXD" + ordArtEntities)

      rs = con.prepareStatement("SELECT MAX(JOB_NR) FROM ZB_T_EXPORT_BPUPD").executeQuery()
      val maxJobNumb = if (rs.next()) (rs.getInt(1) != 0) match { case true => rs.getInt(1) + 1; case false => 1 } else 1
      // register start of export in message table
      writeInMsgTable(con, msgType, "Start BBXD Job: " + maxJobNumb.toString, RootAppConstants.PRIORITY_INFO, null)
      // loop over all given articles
      if (ordArtEntities != null && ordArtEntities.size > 0) {
        pStmt = con.prepareStatement("INSERT INTO ZB_T_EXPORT_BPUPD(zb_t_exp_bpupd_id,art_nr,var,ek_gebi_nr,lief_dat,erst_dat,export_dat,lief_nr,best_dat,best_nr,eksg,status,stgrp,job_nr,log_lief_nr,vl_hier_nr) VALUES(?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)")
        ordArtEntities.foreach(ordArt => {
          if (ordArt.actualBuyingPrice != null) {
            pStmt.setLong(1, getBPUPDId(con))
            pStmt.setInt(2, ordArt.articleNumber)
            pStmt.setInt(3, ordArt.variantNumber)
            pStmt.setInt(4, ordArt.bundleNumber)
            pStmt.setDate(5, DateUtil.toSqlDate(ordArt.deliveryDate))
            pStmt.setDate(6, DateUtil.toSqlDate(new Date()))
            pStmt.setTimestamp(7, null)
            pStmt.setInt(8, ordArt.supplierNumber)
            pStmt.setDate(9, DateUtil.toSqlDate(ordArt.orderDate))
            pStmt.setBigDecimal(10, ordArt.orderNumber)
            pStmt.setInt(11, ordArt.puar.intValue)
            pStmt.setString(12, "NEW")
            pStmt.setBigDecimal(13, ordArt.actualBuyingPrice)
            pStmt.setInt(14, maxJobNumb)
            pStmt.setInt(15, ordArt.dcNumber)
            pStmt.setLong(16, ordArt.slHierarchyNumber.longValue)
            pStmt.addBatch
          }
        })
        pStmt.executeBatch
      }

      //write message into log table
      writeInMsgTable(con, msgType, "ENDE BBXD Update Job: " + maxJobNumb.toString(), RootAppConstants.PRIORITY_INFO, null)

      // put this into the job queue
      val ordDate = DateUtil.getCutOffDate()

      // HKA Hier die 1111 als temp. DC da es hier keinen gibt  
      expControl(con, maxJobNumb.longValue(), new JBigInteger("1111"), 0, 0, 0, ordDate, ordDate, 0, RootAppConstants.IF_PRICEUPDATE)

    } catch {
      case e: Exception => {
        log.error("expPriceUpdBBXD has Failed" ,e)
        writeInMsgTable(con, msgType, e.getMessage, RootAppConstants.PRIORITY_ERROR, e.getCause.getMessage)
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
  }*/

  /**  Exported Control The Data*/
  def expControl(con: Connection, projId: Long, slHierNumb: JBigInteger, puar: Int, suplrNumb: Int, dcNumb: Int,
    ordDate: Date, delDate: Date, cycle: Int, expType: Int) {
    var pStmtExpCtrl: PreparedStatement = null
    var rsExpCtrl: ResultSet = null
    val msgs = ListBuffer[Message]()

    var addExp = true
    try {
      pStmtExpCtrl = con.prepareStatement(expControlQry(expType))
      log.debug("Export Control Query :" + expControlQry(expType))
      pStmtExpCtrl.setDate(1, DateUtil.toSqlDate(delDate))
      pStmtExpCtrl.setDate(2, DateUtil.toSqlDate(ordDate))
      pStmtExpCtrl.setInt(3, expType)
      pStmtExpCtrl.setLong(4, cycle.toLong)
      pStmtExpCtrl.setLong(5, slHierNumb.longValue)
      pStmtExpCtrl.setLong(6, projId)
      pStmtExpCtrl.setInt(7, puar)
      pStmtExpCtrl.setInt(8, suplrNumb)
      pStmtExpCtrl.setInt(9, dcNumb)

      rsExpCtrl = pStmtExpCtrl.executeQuery()
      while (rsExpCtrl.next()) {
        //export already started
        if (rsExpCtrl.getLong(1) != 0) addExp = false

        //Meldung wenn Export aus Supplier Assignment (exportType: 1, 4 (<7))
        if (expType != 0 && expType < 7)
          msgs.+=(new Message("exportmessages.export_already_done", Array[String]()))
      }
    } catch {
      case e: Exception => log.error("",e)
    } finally {
      if (pStmtExpCtrl != null) pStmtExpCtrl.close()
      if (rsExpCtrl != null) rsExpCtrl.close()
    }
    if (addExp) {
      try {
        pStmtExpCtrl = con.prepareStatement("insert into zb_t_export_steuerung_xd(T_EXPORT_STEUERUNG_XD_ID,PROJECT_XD_ID,BESTELL_DAT,LIEFER_DAT,STATUS,erste_zweite_lief_kz,vl_hier_lfd,exp_typ,eksg,lief_nr,lager_lief_nr,ERST_PERS_NR,ERST_DAT,AEND_PERS_NR,LETZ_AEND_DAT) values(" + getSteuerungId(con) + ",?,?,?,?,?,?,?,?,?,?,?,?,?,?)")
        pStmtExpCtrl.setLong(1, projId)
        pStmtExpCtrl.setDate(2, DateUtil.toSqlDate(ordDate))
        pStmtExpCtrl.setDate(3, DateUtil.toSqlDate(delDate))
        pStmtExpCtrl.setString(4, RootAppConstants.EXPORTCONTROL_STATUS_PREPARED.toString)
        pStmtExpCtrl.setLong(5, cycle.toLong)
        pStmtExpCtrl.setLong(6, slHierNumb.longValue)
        pStmtExpCtrl.setLong(7, expType)
        pStmtExpCtrl.setInt(8, puar)
        pStmtExpCtrl.setInt(9, suplrNumb)
        pStmtExpCtrl.setInt(10, dcNumb)
        pStmtExpCtrl.setString(11, UFMUtils.trim(filterEnty.userID, 12))
        pStmtExpCtrl.setDate(12, DateUtil.toSqlDate(new Date()))
        pStmtExpCtrl.setString(13, UFMUtils.trim(filterEnty.userID, 12))
        pStmtExpCtrl.setDate(14, DateUtil.toSqlDate(new Date()))
        pStmtExpCtrl.executeUpdate
        log.debug("Export preparation done for export type " + expType + " and Order date: " + ordDate + ", Delivery date: " + delDate)
      } catch {
        case e: Exception => {
          val msgType = expType match {
            case RootAppConstants.IF_105_MDLSORDER_BBXD => "EXP_105_BBXD"
            case RootAppConstants.IF_153_STOREORDER_BBXD => "EXP_153_BBXD"
            case RootAppConstants.IF_PRICEUPDATE => "PRICEUPDATE_EXP"
            case RootAppConstants.IF_105_MDLSORDER_RUSH => "EXP_105_RUSH"
            case RootAppConstants.IF_153_STOREORDER_RUSH => "EXP_153_RUSH"
            case RootAppConstants.IF_105_MDLSORDER_PRED => "EXP_105_PRED"
          }
          writeInMsgTable(con, msgType, e.getMessage, RootAppConstants.PRIORITY_ERROR, e.getCause.getMessage)
          msgs.+=(new Message("exportmessages.export_failed", Array[String] { e.getMessage() }))
        }
      }
    }

  }

  /**Export Order Changes*/
  def expOrdChanges(con: Connection, ordNumbs: Set[JBigDecimal]) = {
    var cStmt: CallableStatement = null
    try {
      cStmt = con.prepareCall("{? = call ZB150K01.export_105_order_changes(?)}")
      ordNumbs.foreach(ordNo => {
        cStmt.registerOutParameter(1, java.sql.Types.VARCHAR)
        // preorder id
        cStmt.setBigDecimal(2, ordNo)
        // Result
        cStmt.execute()
        if (cStmt.getString(1) != null)
          log.error("EXPORTMESSAGES_PREORDER_FAILED: \n" + cStmt.getString(1))
      })
    } catch {
      case e: Exception => log.error("ExpOrdChanges has Failed" ,e)
    } finally {
      if (cStmt != null) cStmt.close()
    }
  }

  /**Export Quantity Update pre Distribution*/
  def expQtyUpdPRED(con: Connection) {
    log.info("Call the stock distribution related expQtyUpdPRED method")
    var pStmtUpdPRED: PreparedStatement = null
    var rsUpdPRED: ResultSet = null

    try {
      pStmtUpdPRED = con.prepareStatement(expQtyUpdPREDQry)
      log.debug("Export Quantity PRED Update Query :" + expQtyUpdPREDQry)
      pStmtUpdPRED.setInt(1, filterEnty.slHierNo)
      pStmtUpdPRED.setInt(2, filterEnty.puar)
      var index = 3
      if (filterEnty.supNo != 0) {
        pStmtUpdPRED.setInt(index, filterEnty.supNo)
        index += 1
      }
      if (filterEnty.ordDate != null) {
        pStmtUpdPRED.setDate(index, DateUtil.toSqlDate(filterEnty.ordDate))
        index += 1
      }
      if (filterEnty.deliveryDate != null && filterEnty.delDateUntil == null) {
        pStmtUpdPRED.setDate(index, DateUtil.toSqlDate(filterEnty.deliveryDate))
        index += 1
      } else if (filterEnty.deliveryDate != null && filterEnty.delDateUntil != null) {
        pStmtUpdPRED.setDate(index, DateUtil.toSqlDate(filterEnty.deliveryDate))
        index += 1
        pStmtUpdPRED.setDate(index, DateUtil.toSqlDate(filterEnty.delDateUntil))
        index += 1
      }
      if (filterEnty.dcNo != 0) {
        pStmtUpdPRED.setInt(index, filterEnty.dcNo)
        index += 1
        pStmtUpdPRED.setInt(index, filterEnty.dcNo)
      }

      rsUpdPRED = pStmtUpdPRED.executeQuery()
      val ordNumbs = ListBuffer[JBigDecimal]()
      while (rsUpdPRED.next())
        ordNumbs.+=(new JBigDecimal(rsUpdPRED.getBigDecimal(1).toBigInteger()))
      if (ordNumbs.size > 0) expOrdChanges(con, ordNumbs.toSet)
    } catch {
      case e: Exception => log.error("expQtyUpdPRED has Failed " ,e)
    } finally {
      if (pStmtUpdPRED != null) pStmtUpdPRED.close()
      if (rsUpdPRED != null) rsUpdPRED.close()
    }
  }

  /**Export Order maintenance updated Orders*/
  def expOMUpdOrds(con: Connection, ordEntities: ListBuffer[OrderEntity]) = {
    var cStmt: CallableStatement = null
    try {
      log.debug("ExpOMUpdOrds Qry" + expOMOrdQry)
        cStmt = con.prepareCall(expOMOrdQry)
      
      ordEntities.foreach(ordEnty => {    
           
       ListBuffer.empty.++=(ordEnty.orderArticleList.toList).groupBy(_.orderNumber).foreach(ordNr=> {
       /* UFM-789 If order status is Notified then order will be exported as New  */
         if(ordEnty.status.equalsIgnoreCase(STATUS_NOTIFIED)){ var msg = predOrdGlue.exportPreOrders(ordNr._1.longValueExact(), con)}
        cStmt.registerOutParameter(1, java.sql.Types.VARCHAR)
        //cStmt.setBigDecimal(2, new JBigDecimal(ordEnty.getPreOrderNumber))
        cStmt.setBigDecimal(2,  ordNr._1)
        cStmt.setString(3, RootAppConstants.STATUS_PRE_ORDER_OM_UPD)
        cStmt.execute()
        if (cStmt.getString(1) != null)
          log.error("EXPORTMESSAGES_PREORDER_FAILED: \n" + cStmt.getString(1))
      
      })
       })
    } catch {
      case e: Exception => log.error("expOMUpdOrds() has Failed" ,e)
    } finally {
      if (cStmt != null) cStmt.close()
    }
  }

  /**
   * update the orders with flag to be identified by VTO-WS as the orders are updated in OM(EX:QU_UPD,PR_UPD etc) & sent out to supplier from application 
   */
  def updateStatus4PreOrd(con: Connection, ordEntities: ListBuffer[OrderEntity])={
    var pStmt: PreparedStatement = null
    var pStmtHead: PreparedStatement = null
    try {
      
      pStmt = con.prepareStatement(upStatus4WSPreOrd)
      pStmtHead = con.prepareStatement(updateHeadStatus)
      ordEntities.foreach(ordEnty => {
       ListBuffer.empty.++=(ordEnty.orderArticleList.toList).groupBy(_.orderNumber).foreach(ordNr=> {
        pStmt.setBigDecimal(1,  ordNr._1)
        pStmt.executeUpdate()
        pStmtHead.setBigDecimal(1, ordNr._1)
        pStmtHead.executeUpdate()
      })
       })
    } catch {
      case e: Exception => log.error("updateStatus4PreOrd() has Failed" ,e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (pStmtHead != null) pStmtHead.close()
    }
  }
  /**
   * update the orders with flag to be identified by VTO-WS as the orders are updated in Notified) & sent out to supplier from application 
   */
  def updateStatus4ConfirmNotifiedOrds(con: Connection, ordEntities: ListBuffer[OrderEntity])={
    var retResult = 0
    try {
      ordEntities.foreach(order => {
        updateHeadStatus4ConfirmNotifyOrds(order, con)
        if (order.orderArticleList != null && order.orderArticleList.size() > 0) updatedArtStatus4CinfirmNotifyOrds(order, con)
      /* if(order.projectXD != "NULL"){ order.projectXD.status match {
          case (RootAppConstants.IN_PREPARATION | RootAppConstants.NEW) => updateProjectStatus(order, con)
          case _ => //log.info("Project status is not in InPre or NEW")
        }}*/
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
 /* UFM-789 Updating Bestell_status for VTO supplier   */
  def updateHeadStatus4ConfirmNotifyOrds(order: OrderEntity, con: Connection) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updateOrdStatus)
      pStmt.setString(1, RootAppConstants.STATUS_EXP)
      pStmt.setDate(2, DateUtil.toSqlDate(order.orderDate))
      pStmt.setString(3, UFMUtils.trim(filterEnty.userID, 12)) // updated persion
      pStmt.setLong(4, order.getPreOrderNumber.intValue())
      pStmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updateHeadStatus4ConfirmNotifyOrds() operation is  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("updateHeadStatus4ConfirmNotifyOrds() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } //end of updateHeadStatus4ConfirmNotifyOrds
  
  /** UFM-789 update Pre order article status to WWS  using preOrderId for VTO supplier */
  def updatedArtStatus4CinfirmNotifyOrds(order: OrderEntity, con: Connection) {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updateArtStatusQry)
      order.getOrderArticleList.foreach(preOrdEle => {
        pStmt.setString(1,  RootAppConstants.STATUS_WWS) // new Exp status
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
        log.error("updatedArtStatus4CinfirmNotifyOrds() operation is  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("updatedArtStatus4CinfirmNotifyOrds() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally

  }
  
 /* *//** To Update Project Status to OPE if Project Status is in OPEN or INPRE *//*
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
  }*/
  
  /**
   * writes messages to table
   */
  def writeInMsgTable(con: Connection, msgType: String, msg: String, prio: String, sqlErr: String) = {

    var cStmt: CallableStatement = null
    try {
      log.debug("WriteInMsgTable" + msg)
      cStmt = con.prepareCall(writeInMsgTbleQry)
      cStmt.setString(1, msgType)
      cStmt.setString(2, msg)
      cStmt.setString(3, prio)
      cStmt.setString(4, sqlErr)
      cStmt.execute()
    } catch {
      case e: Exception => log.error("writeInMsgTable() has Failed" ,e)
    } finally {
      if (cStmt != null) cStmt.close()
    }
  }

  /**Updated Status for Supplier no*/
 /* def setUpdStatusForSuplrNo(con: Connection, suplrNo: Long, includeNullQties: Boolean, ordTyp: Int, updMode: String) {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      if (ordTyp == RootAppConstants.ORDER_TYPE_BBXD_ORDER_UPDATE || ordTyp == RootAppConstants.ORDER_TYPE_RUSH_ORDER_UPDATE) {
        val setUpdStatusForSuplrNoQry = updBBXDOrdQry + getClauseForBBXDOrderUpdate(includeNullQties, ordTyp)
        pstmt = con.prepareStatement(setUpdStatusForSuplrNoQry)
        log.debug("setUpdStatusForSuplrNoQry" + setUpdStatusForSuplrNoQry)
        pstmt.setString(1, RootAppConstants.STATUS_BBXD_OR_RUSH_ORDER_ART_UPD_EXPORTED)
        pstmt.setInt(2, filterEnty.slHierNo)
        pstmt.setInt(3, filterEnty.puar)
        pstmt.setLong(4, suplrNo)

        if (ordTyp == RootAppConstants.ORDER_TYPE_BBXD_ORDER_UPDATE) pstmt.setString(5, RootAppConstants.ORDER_TYPE_BBXD_SUPPLIER_ORDER_STRING_UFMPLUS)
        else if (ordTyp == RootAppConstants.ORDER_TYPE_RUSH_ORDER_UPDATE) pstmt.setString(5, RootAppConstants.ORDER_TYPE_RUSH_SUPPLIER_ORDER_STRING_UFMPLUS)

        if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE)) {
          pstmt.setString(6, RootAppConstants.STATUS_BBXD_OR_RUSH_ORDER_ART_PRICE_UPDATED)
          pstmt.setString(7, RootAppConstants.STATUS_BBXD_OR_RUSH_ORDER_ART_PRICE_UPDATED)
        } else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_QUANTITY)) {
          pstmt.setString(6, RootAppConstants.STATUS_BBXD_OR_RUSH_ORDER_ART_QUANTITY_UPDATED)
          pstmt.setString(7, RootAppConstants.STATUS_BBXD_OR_RUSH_ORDER_ART_QUANTITY_UPDATED)
        }

        pstmt.executeUpdate()
      } else if (ordTyp == RootAppConstants.ORDER_TYPE_PRE_ORDER_UPDATE) {
        pstmt = con.prepareStatement(preOrdUpdQry(includeNullQties))
        pstmt.setLong(1, suplrNo)
        var index = 2
        if (filterEnty.ordDate != null) {
          pstmt.setDate(index, DateUtil.toSqlDate(filterEnty.ordDate))
          index += 1
        }
        if (filterEnty.dcNo != 0) {
          pstmt.setInt(index, filterEnty.dcNo)
          index += 1
        }
        if (filterEnty.deliveryDate != null && !filterEnty.deliveryDate.toString().trim().equals("") && filterEnty.delDateUntil == null) {
          pstmt.setDate(index, DateUtil.toSqlDate(filterEnty.deliveryDate))
          index += 1
        } else if (filterEnty.deliveryDate != null && !filterEnty.deliveryDate.toString().trim().equals("") && filterEnty.delDateUntil != null && !filterEnty.delDateUntil.toString().trim().equals("")) {
          pstmt.setDate(index, DateUtil.toSqlDate(filterEnty.deliveryDate))
          index += 1
          pstmt.setDate(index, DateUtil.toSqlDate(filterEnty.delDateUntil))
          index += 1
        }
        if (!includeNullQties) {
          pstmt.setBoolean(index, includeNullQties)
          index += 1
        }
        pstmt.setInt(index, filterEnty.puar)
        index += 1
        pstmt.setInt(index, filterEnty.slHierNo)
        index += 1

        rs = pstmt.executeQuery()
        var inContStockArtIds = ""
        var inCondOrdNumbs = ""
        while (rs.next()) {
          if (rs.getBigDecimal(1) != null) inContStockArtIds += rs.getBigDecimal(1).toString() + ","
          if (rs.getBigDecimal(2) != null) inCondOrdNumbs += rs.getBigDecimal(2).toString() + ","
        }
        if (inCondOrdNumbs.length > 1) {
         // 20130211:BSR:1EGT128078 - Order Maintenance
          inCondOrdNumbs = inCondOrdNumbs.substring(0, inCondOrdNumbs.length - 1)
          pstmt = con.prepareStatement(getUpdQry(updMode, inCondOrdNumbs))
          pstmt.executeUpdate()

        }

      } else if (ordTyp == RootAppConstants.ORDER_TYPE_PRE_ORDER_DISTR_UPDATE) {
       /*pstmt = con.prepareStatement(UpdPreOrdDtstQry + getClauseForPreOrderDistUpdate(includeNullQties, suplrNo))
        pstmt.setString(1, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED)
        pstmt.setString(2, filterEnty.ordType)
        pstmt.setInt(3, filterEnty.slHierNo)
        pstmt.setInt(4, filterEnty.puar)
        pstmt.setString(5, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_QUANTITY_UPDATED)
        pstmt.setString(6, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED)
        pstmt.setString(7, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED)
        pstmt.executeUpdate() */ 
      }

    } catch {
      case sqlE: SQLException => {
        log.error("setUpdStatusForSuplrNo() operation has failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("setUpdStatusForSuplrNo() operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally

  } */

  /** Operation to Export Orders */
  /*def doExport(con: Connection,orderIdList:List[Long]): (Int, Boolean) = {
    var result = 0
    var mdlsExpDone = true
    try {
      *//** Operation to SET Suppliers Order Status to EXP *//*
      result = doCallSetOrderStatus(filterEnty, RootAppConstants.ORDER_STATUS_EXP, RootAppConstants.ORDER_STATUS_ORDERED, false, con, orderIdList)
      *//** Operation to SET STOCK Order Distribution Order Status to EPR *//*
      result = setStockOrderDistributionStatus(filterEnty, RootAppConstants.STATUS_STORE_ORDER_ARTICLE_NEW, true, con, orderIdList)
      *//** Operation to Export Control for MDLS *//*
     if(!filterEnty.isBBXDDSDSupplier==true){
      val res = doCallExportBBXD(filterEnty, con)
      mdlsExpDone = res._2
     }
      *//** Operation to Export Control for STORE *//*
      result = doCallUpdateOrdBBXD(filterEnty, con)
    } catch {
      case sqlE: SQLException => {
        log.error("doExport() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doExport() operation is failed")
        result = -1
        throw e
      }
    }
    (result, mdlsExpDone)
  }
  */
  /** Operation to Export Orders */
  def doExport1(con: Connection,orderIdList:HashMap[SCEntity, List[Long]]): (Int, Boolean) = {
    var result = 0
    var mdlsExpDone = true
    try {
      /** Operation to SET Suppliers Order Status to EXP */
     val ordNrsLst= orderIdList.filter{x=> (x._1.isVTOService)}.flatMap(_._2).toList
      result = doCallSetOrderStatus1(filterEnty, RootAppConstants.ORDER_STATUS_EXP, RootAppConstants.ORDER_STATUS_ORDERED, false, con, orderIdList)
      /** Operation to SET STOCK Order Distribution Order Status to EPR */
      result = setStockOrderDistributionStatus(filterEnty, RootAppConstants.STATUS_STORE_ORDER_ARTICLE_NEW, true, con)
      /** Operation to Export Control for MDLS */
     if(!filterEnty.isBBXDDSDSupplier==true){
      val res = doCallExportBBXD(filterEnty, con,ordNrsLst.size>0)
      mdlsExpDone = res._2
     }
      /** Operation to Export Control for STORE */
      result = doCallUpdateOrdBBXD(filterEnty, con)
    } catch {
      case sqlE: SQLException => {
        log.error("doExport() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doExport() operation is failed")
        result = -1
        throw e
      }
    }
    (result, mdlsExpDone)
  }

  /** Operation to SET Suppliers Order Status to EXP */
  
  /*def doCallSetOrderStatus(saFilterEntity: SCFilterEntity, newStatus: String, oldStatus: String, includeNullQuantities: Boolean, con: Connection, orderIdList:List[Long]): Int = {
    var result = 0
    try {
      if (saFilterEntity.cutoffTime.toString.equalsIgnoreCase("1+2")) {
       tus(saFilterEntity, newStatus, oldStatus, RootAppConstants.CUT_OFF_TIME_1, includeNullQuantities, con,orderIdList)
        result = setOrderStatus(saFilterEntity, newStatus, oldStatus, RootAppConstants.CUT_OFF_TIME_1, includeNullQuantities, con,orderIdList)        if (result > 0) result = setOrderStatus(saFilterEntity, newStatus, oldStatus, RootAppConstants.CUT_OFF_TIME_2, includeNullQuantities, con,orderIdList)
      } else result = setOrderStatus(saFilterEntity, newStatus, oldStatus, saFilterEntity.cutoffTime, includeNullQuantities, con,orderIdList)
    } catch {
      case sqlE: SQLException => {
        log.error("doCallSetOrderStatus() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doCallSetOrderStatus() operation is failed")
        result = -1
        throw e
      }
    } finally {
    }
    result
  }
  */
  /** Operation to SET Suppliers Order Status to EXP */
  def doCallSetOrderStatus1(saFilterEntity: SCFilterEntity, newStatus: String, oldStatus: String, includeNullQuantities: Boolean, con: Connection, orderIdList:HashMap[SCEntity, List[Long]]): Int = {
    var result = 0
    try {
      if (saFilterEntity.cutoffTime.toString.equalsIgnoreCase("1+2")) {
        result = setOrderStatus1(saFilterEntity, newStatus, oldStatus, RootAppConstants.CUT_OFF_TIME_1, includeNullQuantities, con,orderIdList)
        if (result > 0) result = setOrderStatus1(saFilterEntity, newStatus, oldStatus, RootAppConstants.CUT_OFF_TIME_2, includeNullQuantities, con,orderIdList)
      } else result = setOrderStatus1(saFilterEntity, newStatus, oldStatus, saFilterEntity.cutoffTime, includeNullQuantities, con,orderIdList)
    } catch {
      case sqlE: SQLException => {
        log.error("doCallSetOrderStatus() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doCallSetOrderStatus() operation is failed")
        result = -1
        throw e
      }
    } finally {
    }
    result
  }

  /** Operation to SET STOCK Order Distribution Order Status to EPR */
  
  /*def setOrderStatus(saFilterEntity: SCFilterEntity, newStatus: String, oldStatus: String, cycle: Int, includeNullQuantities: Boolean, con: Connection, orderIdList:List[Long]): Int = {
    log.debug("SetOrderStatus")
    var pstmt: PreparedStatement = null
    var result = 1
    try {

      if (newStatus != null && (newStatus == RootAppConstants.STATUS_ORDER_EXP || newStatus == RootAppConstants.STATUS_ORDER_EXP_TD || newStatus == RootAppConstants.STATUS_ORDER_EXP_MDLS))
      
        updateOrderStatus(saFilterEntity, newStatus, oldStatus, cycle, includeNullQuantities, con, orderIdList)
      //val ordNums = getOrdNumsToUpdBBXDEPRStatus(saFilterEntity, oldStatus, cycle, includeNullQuantities, con)
      val findBBXDOrdNumQry = getBBXDEXPOrdNumQuery + getStoreGroupIdQry(saFilterEntity) + getBBXDOrdNumInEPRConditionQuery(oldStatus, includeNullQuantities)
      val updStatysQry = updateBBXDStatusQuery(findBBXDOrdNumQry)
        pstmt = con.prepareStatement(updStatysQry)
        log.debug("UpdOrdStatus for supplier In ZB_BestellungQuery" +updStatysQry)
        pstmt.setString(1, newStatus) // new Status
        pstmt.setString(2, UFMUtils.trim(saFilterEntity.userID, 12)) // updated person
        pstmt.setInt(3, RootApp.vl_HierLfd) // SLHierLfd
        pstmt.setDate(4, DateUtil.toSqlDate(saFilterEntity.ordDate)) // Order date
        pstmt.setDate(5, DateUtil.toSqlDate(saFilterEntity.deliveryDate)) // Delivery date
        pstmt.setLong(6, saFilterEntity.projectID) // projectId 
        pstmt.setInt(7, cycle) //cutOffTime
        pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("setOrderStatus() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("setOrderStatus() operation is failed")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    }
    result
  } // End of setOrderStatus
*/
  /** Operation to SET STOCK Order Distribution Order Status to EPR */
  def setOrderStatus1(saFilterEntity: SCFilterEntity, newStatus: String, oldStatus: String, cycle: Int, includeNullQuantities: Boolean, con: Connection, orderIdList: HashMap[SCEntity, List[Long]]): Int = {
    log.debug("SetOrderStatus")
    var pstmt: PreparedStatement = null
    var result = 1
    try {

      if (newStatus != null && (newStatus == RootAppConstants.STATUS_ORDER_EXP || newStatus == RootAppConstants.STATUS_ORDER_EXP_TD || newStatus == RootAppConstants.STATUS_ORDER_EXP_MDLS))
        updateOrderStatus1(saFilterEntity, newStatus, oldStatus, cycle, includeNullQuantities, con, orderIdList)

      pstmt = con.prepareStatement(updateOrderQuery)
      orderIdList.foreach(ele=>{
      log.debug("UpdOrdStatus for supplier In ZB_BestellungQuery" + updateOrderQuery)
      ele._2.foreach(orderId => {
        pstmt.setString(1, newStatus) // new Status
        pstmt.setString(2, ele._1.faxStatus) // new Status
        pstmt.setInt(3, ele._1.commWayStatus) // new Status
        pstmt.setString(4, UFMUtils.trim(saFilterEntity.userID, 12)) // updated person
        pstmt.setLong(5, orderId) // tid 
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      } )

    } catch {
      case sqlE: SQLException => {
        log.error("setOrderStatus() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("setOrderStatus() operation is failed")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    }
    result
  } // End of setOrderStatus
  
  


  /** To Update status of BBXD order to EPR*/
  
 /* def updateOrderStatus(saFilterEntity: SCFilterEntity, newStatus: String, oldStatus: String, cycle: Int, includeNullQuantities: Boolean, con: Connection, orderIdList:List[Long]) {
    var pstmt: PreparedStatement = null
    val updBBXDEXPStatusQuery = updateBBXDEXPStatusQueryHead(newStatus).toString + updateBBXDEPRStatusQuery + getStoreGroupIdQry(saFilterEntity) + updateBBXDEPRStatusQueryEnd(saFilterEntity, oldStatus, cycle, includeNullQuantities, con)
    try {
      pstmt = con.prepareStatement(updBBXDEXPStatusQuery.trim())
      log.debug(" updBBXDEXPStatusQuery : " + updBBXDEXPStatusQuery)
      pstmt.setDate(1, DateUtil.toSqlDate(saFilterEntity.ordDate)) // Order date
      pstmt.setDate(2, DateUtil.toSqlDate(saFilterEntity.deliveryDate)) // Delivery date
      pstmt.setInt(3, cycle) //cutOffTime
      pstmt.setInt(4, RootApp.vl_HierLfd) // SLHierLfd
      pstmt.setLong(5, saFilterEntity.projectID) // projectId
      pstmt.setString(6, RootAppConstants.ORDER_TYPE_BBXD_SUPPLIER_ORDER_STRING_UFMPLUS) // ordertype
      pstmt.setInt(7, RootApp.vl_HierLfd) // SLHierLfd
      pstmt.setDate(8, DateUtil.toSqlDate(saFilterEntity.ordDate)) // Order date
      pstmt.setDate(9, DateUtil.toSqlDate(saFilterEntity.deliveryDate)) // Delivery date
      pstmt.setLong(10, saFilterEntity.projectID) // projectId 
      pstmt.setInt(11, cycle) //cutOffTime
      pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updateOrderStatus SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateOrderStatus operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
  } // end of updateBBXDEXPStatus
 */ 
  /** To Update status of BBXD order to EPR*/
  def updateOrderStatus1(saFilterEntity: SCFilterEntity, newStatus: String, oldStatus: String, cycle: Int, includeNullQuantities: Boolean, con: Connection, orderIdList:HashMap[SCEntity, List[Long]]) {
    var pstmt: PreparedStatement = null
    val updBBXDEXPStatusQuery = updateBBXDEXPStatusQueryHead1(newStatus)
    try {
       val ordNrsLst= orderIdList.filter{x=> (x._1.isVTOService)}.flatMap(_._2).toList
      pstmt = con.prepareStatement(updBBXDEXPStatusQuery.trim())
      log.debug(" updBBXDEXPStatusQuery : " + updBBXDEXPStatusQuery)
      orderIdList.flatMap(_._2).foreach(ordNr => {
        pstmt.setString(1, if(ordNrsLst.contains(ordNr))RootAppConstants.STATUS_WWS else RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED)
        pstmt.setString(2, if(ordNrsLst.contains(ordNr))RootAppConstants.STATUS_WWS else RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED)
        pstmt.setString(3, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setLong(4, ordNr)
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      
    } catch {
      case sqlE: SQLException => {
        log.error("updateOrderStatus SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateOrderStatus operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
  } // end of updateBBXDEXPStatus

  /* Operation to add additional information while updating the Store Distributed Details*/
  def updateBBXDEPRStatusQueryEnd(saFilterEntity: SCFilterEntity, oldStatus: String, cycle: Int, includeNullQuantities: Boolean, con: Connection): StringBuffer = {
    val updateQuery = new StringBuffer()

    if (oldStatus != null) {
      updateQuery.append(" AND (dist.bestell_status IN ('" + oldStatus.trim + "')")
     // updateQuery.append(" OR (NVL(zbkz.soll_menge_1, 0) + NVL(zbkz.soll_menge_2, 0) + NVL(zbkz.soll_menge_3, 0) + NVL(zbkz.soll_menge_4, 0) = 0")
      updateQuery.append(" OR dist.bestell_status IN ('" + RootAppConstants.STATUS_ORDER_NEW
        + "','" + RootAppConstants.STATUS_ORDER_NOTIFIED + "'))")
    }

    if (!includeNullQuantities) {
     // updateQuery.append(" AND (NVL(zbkz.akt_menge_1, 0) + NVL(zbkz.akt_menge_2, 0) + NVL(zbkz.akt_menge_3, 0) + NVL(zbkz.akt_menge_4, 0) = 0")
   //   updateQuery.append(" OR (NVL(zbkz.soll_menge_1, 0) + NVL(zbkz.soll_menge_2, 0) + NVL(zbkz.soll_menge_3, 0) + NVL(zbkz.soll_menge_4, 0) = 0")
   //   updateQuery.append(" AND dist.bestell_status IN ('" + RootAppConstants.STATUS_ORDER_NEW
   //     + "','" + RootAppConstants.STATUS_ORDER_NOTIFIED + "')))")
    }
    updateQuery.append(" ) ")
    val findBBXDOrdNumQry = getBBXDEXPOrdNumQuery + getStoreGroupIdQry(saFilterEntity) + getBBXDOrdNumInEPRConditionQuery(oldStatus, includeNullQuantities)
   /* var ordNums = getOrdNumsToUpdBBXDEPRStatus(saFilterEntity, oldStatus, cycle, includeNullQuantities, con)
    if (ordNums.trim.size < 1) ordNums = "0"*/

    updateQuery.append(" and tid_lief in(" + findBBXDOrdNumQry + ")")

    updateQuery.append(" and akt_menge_1 > 0")
    updateQuery
  }

  /** This method is used to get BBXD order numbers to update status*/

  /*def getOrdNumsToUpdBBXDEPRStatus(saFilterEntity: SCFilterEntity, oldStatus: String, cycle: Int, includeNullQuantities: Boolean, con: Connection): String = {
    var OrdNums = ""
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val findBBXDOrdNumQry = getBBXDEXPOrdNumQuery + getStoreGroupIdQry(saFilterEntity) + getBBXDOrdNumInEPRConditionQuery(oldStatus, includeNullQuantities)
    try {
      pstmt = con.prepareStatement(findBBXDOrdNumQry)
      log.debug(" findBBXDOrdNumQry : " + findBBXDOrdNumQry)
      pstmt.setInt(1, RootApp.vl_HierLfd) // SLHierLfd
      pstmt.setDate(2, DateUtil.toSqlDate(saFilterEntity.ordDate)) // Order date
      pstmt.setDate(3, DateUtil.toSqlDate(saFilterEntity.deliveryDate)) // Delivery date
      pstmt.setLong(4, saFilterEntity.projectID) // projectId 
      pstmt.setInt(5, cycle) //cutOffTime
      rs = pstmt.executeQuery()
      while (rs.next()) {
        OrdNums += (rs.getString("ordNum") + ",")
      }
      if (OrdNums.size > 0) OrdNums = OrdNums.dropRight(1)
    } catch {
      case sqlE: SQLException => {
        log.error("findBBXDOrdNumQry() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("findBBXDOrdNumQry() operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of try

    OrdNums
  }
*/
  def getStoreGroupIdQry(saFilterEntity: SCFilterEntity): String = {
    saFilterEntity.selStGroupId.nonEmpty match {
      case true => " and dist.STATUS = '" + saFilterEntity.selStGroupId + "' "
      case _ => " and dist.STATUS is Null "
    }
  }

  /** Get The BBXD OrderNumInConditionQuery of Supplier assignment*/
  def getBBXDOrdNumInEPRConditionQuery(oldStatus: String, includeNullQuantities: Boolean) = {
    val updateQuery = new StringBuffer()
    if (oldStatus != null) {
      updateQuery.append(" AND (dist.bestell_status IN ('" + oldStatus.trim() + "')")
      updateQuery.append(" OR dist.bestell_status IN ('" + RootAppConstants.STATUS_ORDER_NEW + "'))")
    //  updateQuery.append(" AND (NVL(zbkz.soll_menge_1, 0) + NVL(zbkz.soll_menge_2, 0) + NVL(zbkz.soll_menge_3, 0) + NVL(zbkz.soll_menge_4, 0)) = 0))")
    }

    if (!includeNullQuantities) {
   //   updateQuery.append(" AND ((NVL(zbkz.akt_menge_1, 0) + NVL(zbkz.akt_menge_2, 0) + NVL(zbkz.akt_menge_3, 0) + NVL(zbkz.akt_menge_4, 0)) = 0")
  //    updateQuery.append(" OR (NVL(zbkz.soll_menge_1, 0) + NVL(zbkz.soll_menge_2, 0) + NVL(zbkz.soll_menge_3, 0) + NVL(zbkz.soll_menge_4, 0)) = 0)")
    }
    updateQuery
  }

  /** Operation to SET STOCK Order Distribution Order Status to EPR */
  def setStockOrderDistributionStatus(saFilterEntity: SCFilterEntity, status: String, includeNullQuantities: Boolean, con: Connection): Int = {
    var result = 0
    try {
      if (saFilterEntity.cutoffTime.toString().equalsIgnoreCase("1+2")) {
        result = setStockOrderStatus(saFilterEntity, status, RootAppConstants.CUT_OFF_TIME_1, includeNullQuantities, con)
        if (result > 0) result = setStockOrderStatus(saFilterEntity, status, RootAppConstants.CUT_OFF_TIME_2, includeNullQuantities, con)
      } else result = setStockOrderStatus(saFilterEntity, status, saFilterEntity.cutoffTime, includeNullQuantities, con)
    } catch {
      case sqlE: SQLException => {
        log.error("setStockOrderDistributionStatus() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("setStockOrderDistributionStatus() operation is failed")
        result = -1
        throw e
      }
    } finally {
    }
    result
  }

  /** Operation to SET STOCK Order Distribution Order Status to EPR */
  /*def setStockOrderDistributionStatus1(saFilterEntity: SCFilterEntity, status: String, includeNullQuantities: Boolean, con: Connection, orderIdList:List[Long]): Int = {
    var result = 0
    try {
      if (saFilterEntity.cutoffTime.toString().equalsIgnoreCase("1+2")) {
        result = setStockOrderStatus(saFilterEntity, status, RootAppConstants.CUT_OFF_TIME_1, includeNullQuantities, con)
        if (result > 0) result = setStockOrderStatus(saFilterEntity, status, RootAppConstants.CUT_OFF_TIME_2, includeNullQuantities, con)
      } else result = setStockOrderStatus(saFilterEntity, status, saFilterEntity.cutoffTime, includeNullQuantities, con)
    } catch {
      case sqlE: SQLException => {
        log.error("setStockOrderDistributionStatus() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("setStockOrderDistributionStatus() operation is failed")
        result = -1
        throw e
      }
    } finally {
    }
    result
  }
*/
  /** To Update status of BBXD order to EPR*/
  def setStockOrderStatus(saFilterEntity: SCFilterEntity, status: String, cycle: Int, includeNullQuantities: Boolean, con: Connection): Int = {
    var result = 1
    var pstmt: PreparedStatement = null
    val updStockDistQuery = updateStockDisbQry
    try {
     
      val stockDisb = getStockDisbDtls1(saFilterEntity, status, cycle, includeNullQuantities, con)
      pstmt = con.prepareStatement(updStockDistQuery)
      pstmt.setString(1, RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED)
      pstmt.setString(2, RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED)
      log.debug("setStockOrderStatus : " + updStockDistQuery)
      if (stockDisb.size > 0) {
        stockDisb.foreach(record => {
          pstmt.setLong(3, record._1)
          pstmt.setLong(4, record._2)
          pstmt.addBatch()
        })
        pstmt.executeBatch()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("setStockOrderStatus SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("setStockOrderStatus operation is failed")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } // end of updateBBXDEXPStatus

  /* Operation to find the Stock Distributed Orders*/
  def getStockDisbDtls(saFilterEntity: SCFilterEntity, status: String, cycle: Int, includeNullQuantities: Boolean, con: Connection): ListBuffer[(Long, Long)] = {
    val stckbbxd = ListBuffer[(Long, Long)]()
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val findStockDisbQry = getStockDisbQry + getCluaseForStockDisb(includeNullQuantities)
    try {
      pstmt = con.prepareStatement(findStockDisbQry)
      log.debug(" getStockDisbDtls : " + findStockDisbQry)
      pstmt.setString(1, RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS) // ordertype
      pstmt.setInt(2, RootApp.vl_HierLfd) // SLHierLfd
      pstmt.setLong(3, saFilterEntity.projectID) // projectId
      pstmt.setDate(4, DateUtil.toSqlDate(saFilterEntity.ordDate)) // Order date
      pstmt.setDate(5, DateUtil.toSqlDate(saFilterEntity.deliveryDate)) // Delivery date
      pstmt.setInt(6, cycle) //cutOffTime
      pstmt.setString(7, RootAppConstants.ORDER_TYPE_PRE_ORDER_DISTR_STRING) // ordertype
      pstmt.setString(8, RootAppConstants.ORDER_TYPE_STOCK_ASSIGN_STRING_UFMPLUS) // ordertype
      pstmt.setString(9, RootAppConstants.ORDER_TYPE_BBXD_STORE_ORDER_STRING_UFMPLUS) // ordertype
      pstmt.setString(10, status) // status
      pstmt.setString(11, status) // status
      rs = pstmt.executeQuery()
      while (rs.next()) {
        stckbbxd.+=((rs.getLong("tid"), rs.getLong("tid_lief")))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getStockDisbDtls() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getStockDisbDtls() operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of try

    stckbbxd
  }

   /* Operation to find the Stock Distributed Orders*/
  def getStockDisbDtls1(saFilterEntity: SCFilterEntity, status: String, cycle: Int, includeNullQuantities: Boolean, con: Connection): ListBuffer[(Long, Long)] = {
    val stckbbxd = ListBuffer[(Long, Long)]()
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val findStockDisbQry = getStockDisbQry1 + getCluaseForStockDisb(includeNullQuantities)
    try {
      pstmt = con.prepareStatement(findStockDisbQry)
      log.debug(" getStockDisbDtls : " + findStockDisbQry)
      pstmt.setString(1, RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS) // ordertype
      //pstmt.setInt(2, RootApp.vl_HierLfd) // SLHierLfd
      pstmt.setLong(2, saFilterEntity.projectID) // projectId
      pstmt.setDate(3, DateUtil.toSqlDate(saFilterEntity.ordDate)) // Order date
      pstmt.setDate(4, DateUtil.toSqlDate(saFilterEntity.deliveryDate)) // Delivery date
      pstmt.setInt(5, cycle) //cutOffTime
      pstmt.setString(6, RootAppConstants.ORDER_TYPE_PRE_ORDER_DISTR_STRING) // ordertype
      pstmt.setString(7, RootAppConstants.ORDER_TYPE_STOCK_ASSIGN_STRING_UFMPLUS) // ordertype
      pstmt.setString(8, RootAppConstants.ORDER_TYPE_BBXD_STORE_ORDER_STRING_UFMPLUS) // ordertype
      pstmt.setString(9, status) // status
      pstmt.setString(10, status) // status
      rs = pstmt.executeQuery()
      while (rs.next()) {
        stckbbxd.+=((rs.getLong("tid"), rs.getLong("tid_lief")))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getStockDisbDtls() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getStockDisbDtls() operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of try

    stckbbxd
  }


  /* Operation to add additional information while getting the Stock Distributed Orders*/
  def getCluaseForStockDisb(includeNullQuantities: Boolean): StringBuffer = {
    val updateQuery = new StringBuffer()
    if (!includeNullQuantities) {
      updateQuery.append(" AND (NVL(distributionArticle.akt_menge_1, 0) + NVL(distributionArticle.akt_menge_2, 0) + NVL(distributionArticle.akt_menge_3, 0) + NVL(distributionArticle.akt_menge_4, 0) > 0")
      updateQuery.append(" OR NVL(distributionArticle.soll_menge_1, 0) + NVL(distributionArticle.soll_menge_2, 0) + NVL(distributionArticle.soll_menge_3, 0) + NVL(distributionArticle.soll_menge_4, 0) > 0)")
    }
    updateQuery
  }

  /* Operation to find the Stock Distributed Orders*/
  def doCallExportBBXD(saFilterEntity: SCFilterEntity, con: Connection,isvto:Boolean=false): (Int, Boolean) = {
    var result = (0, true) // (result,expDone)
    try {
      if (saFilterEntity.cutoffTime.toString.equalsIgnoreCase("1+2")) {
        result = exportBBXDOrders(saFilterEntity, RootAppConstants.CUT_OFF_TIME_1, con,isvto)
        if (result._1 > 0) result = exportBBXDOrders(saFilterEntity, RootAppConstants.CUT_OFF_TIME_2, con,isvto)
      } else result = exportBBXDOrders(saFilterEntity, saFilterEntity.cutoffTime, con,isvto)
    } catch {
      case sqlE: SQLException => {
        log.error("doCallExportBBXD() SQL operation is failed")
        result = (-1, false)
        throw sqlE
      }
      case e: Throwable => {
        log.error("doCallExportBBXD() operation is failed")
        result = (-1, false)
        throw e
      }
    } finally {
    }
    result
  }

  /**  Get The Export updateOrderpoolBBXD of Supplier assignment*/
  def doCallUpdateOrdBBXD(saFilterEntity: SCFilterEntity, con: Connection,isvto:Boolean=false): Int = {
    var result = 0
    try {
      if (saFilterEntity.cutoffTime.toString().equalsIgnoreCase("1+2")) {
        result = updateOrderpoolBBXD(saFilterEntity, RootAppConstants.CUT_OFF_TIME_1, con,isvto)
        if (result > 0) result = updateOrderpoolBBXD(saFilterEntity, RootAppConstants.CUT_OFF_TIME_2, con,isvto)
      } else result = updateOrderpoolBBXD(saFilterEntity, saFilterEntity.cutoffTime, con,isvto)
    } catch {
      case sqlE: SQLException => {
        log.error("doCallUpdateOrdBBXD() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doCallUpdateOrdBBXD() operation is failed")
        result = -1
        throw e
      }
    } finally {
    }
    result
  }

  /**  Get The Export BBXDOrders of Supplier assignment*/
  def exportBBXDOrders(filterEnty: SCFilterEntity, cycle: Int, con: Connection,isvto:Boolean=false): (Int, Boolean) = {
    var result = 1
    var mdlsExpDone = true
    try {
      val res = exportControl(filterEnty, RootAppConstants.IF_105_MDLSORDER_BBXD.intValue(), cycle, con,isvto)
      mdlsExpDone = res._2
    } catch {
      case e: Exception => {
        log.error("exportBBXDOrders has failed ...")
        result = -1
        throw e
      }
    }
    (result, mdlsExpDone)
  }

  /**  Get The Export updateOrderpoolBBXD of Supplier assignment*/
  def updateOrderpoolBBXD(filterEnty: SCFilterEntity, cycle: Int, con: Connection,isvto:Boolean=false): Int = {
    var result = 1
    try {
      val expTypNr = if(filterEnty.isBBXDDSDSupplier)RootAppConstants.IF_153_STOREORDER_BBXD_DSD.intValue() else RootAppConstants.IF_153_STOREORDER_BBXD.intValue()
     if(filterEnty.isFromPreOrder && filterEnty.isBBXDDSDSupplier==true) exportControlBBXDDSDForPreOrder(filterEnty, expTypNr, cycle, con,isvto)
      else exportControl(filterEnty, expTypNr, cycle, con,isvto)
    } catch {
      case e: Exception => {
        log.error("updateOrderpoolBBXD has failed ...")
        result = -1
        throw e
      }
    }
    result
  }
  /** Operation to Export Control for MDLS/STORE */
  def exportControl(filterEnty: SCFilterEntity, exportType: Int, cycle: Int, con: Connection,isvto:Boolean=false): (ListBuffer[Message], Boolean) = {
    var pStmt: PreparedStatement = null
    var pStmt1: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val msgs = ListBuffer[Message]()
    var mdlsExpDone = true
    var addExport = true
    var isZeroStatusExist = false
    val param = if (exportType >= 7 && exportType != 20 ) new String(" AND status = 1 ") else new String("")
    val exportControlQuery = getExpControlId + param

    try {
      log.debug("ExportControl" + exportControlQuery)
      pStmt = con.prepareStatement(exportControlQuery)
      pStmt.setDate(1, DateUtil.toSqlDate(filterEnty.deliveryDate))
      pStmt.setDate(2, DateUtil.toSqlDate(filterEnty.ordDate))
      pStmt.setInt(3, exportType)
      pStmt.setInt(4, cycle)
      pStmt.setInt(5, RootApp.vl_HierLfd)
      pStmt.setLong(6, filterEnty.projectID)

      

      rs = pStmt.executeQuery()

      while (rs.next()) {
        if (rs.getInt("ecId") != 0 && addExport) {
          addExport = false
          //Meldung wenn Export aus Supplier Assignment (exportType: 1, 4 (<7))
          if(rs.getInt("status") ==0) isZeroStatusExist = true
          else if (exportType != 0 && exportType < 7 ) {
            msgs.+=(new Message("exportmessages.export_already_done", Array[String]()))
          }
        }
      }
      if (addExport) {

        val ec_Id = getExportControl_id(con)
        pStmt1 = con.prepareStatement(insertExportSterungQuery)
        log.debug("ExportControl" + insertExportSterungQuery)
        var expStatus = getSterungTableStatus(filterEnty.puar, exportType, con)
        if (expStatus == 6) mdlsExpDone = false
        expStatus= if(isvto)RootAppConstants.EXPORTCONTROL_STATUS_WAITING   else  expStatus
        if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue() && (filterEnty.isBBXDDSDSupplier==true) && !isvto)expStatus = RootAppConstants.EXPORTCONTROL_STATUS_PREPARED else if(exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue()) expStatus = RootAppConstants.EXPORTCONTROL_STATUS_WAITING


        pStmt1.setInt(1, ec_Id) // ediD
        pStmt1.setDate(2, DateUtil.toSqlDate(filterEnty.ordDate))
        pStmt1.setDate(3, DateUtil.toSqlDate(filterEnty.deliveryDate))
        pStmt1.setInt(4, expStatus)
        pStmt1.setInt(5, cycle)
        pStmt1.setInt(6, exportType)
        pStmt1.setLong(7, filterEnty.projectID)
        pStmt1.setInt(8, RootApp.vl_HierLfd)
        pStmt1.setString(9, UFMUtils.trim(filterEnty.userID, 12))
        pStmt1.setString(10, UFMUtils.trim(filterEnty.userID, 12))

        filterEnty.selStGroupId.nonEmpty match {
          case true => pStmt1.setInt(11, filterEnty.selStGroupId.toInt)
          case _ => pStmt1.setNull(11, Types.INTEGER)
        }
        pStmt1.executeUpdate()
      } else if (!addExport && isZeroStatusExist) {
        var expStatus = getSterungTableStatus(filterEnty.puar, exportType, con)
        expStatus= if(isvto)RootAppConstants.EXPORTCONTROL_STATUS_WAITING   else  expStatus
        if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue() && (filterEnty.isBBXDDSDSupplier == true) && !isvto) expStatus = RootAppConstants.EXPORTCONTROL_STATUS_PREPARED
        else if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue()) expStatus = RootAppConstants.EXPORTCONTROL_STATUS_WAITING
        log.debug("updateExpControlId" + updateExpControlId)
        pStmt = con.prepareStatement(updateExpControlId)
        pStmt.setInt(1, expStatus)
        pStmt.setDate(2, DateUtil.toSqlDate(filterEnty.deliveryDate))
        pStmt.setDate(3, DateUtil.toSqlDate(filterEnty.ordDate))
        pStmt.setInt(4, exportType)
        pStmt.setInt(5, cycle)
        pStmt.setInt(6, RootApp.vl_HierLfd)
        pStmt.setLong(7, filterEnty.projectID)

        pStmt.executeUpdate()
      }

    } catch {
      case e: Exception => {
        val msgType = exportType match {
          case RootAppConstants.IF_105_MDLSORDER_BBXD => "EXP_105_BBXD"
          case RootAppConstants.IF_153_STOREORDER_BBXD => "EXP_153_BBXD"
          case RootAppConstants.IF_PRICEUPDATE => "PRICEUPDATE_EXP"
          case RootAppConstants.IF_105_MDLSORDER_RUSH => "EXP_105_RUSH"
          case RootAppConstants.IF_153_STOREORDER_RUSH => "EXP_153_RUSH"
          case RootAppConstants.IF_105_MDLSORDER_PRED => "EXP_105_PRED"
        }
        writeInMsgTable(con, msgType, e.getMessage, RootAppConstants.PRIORITY_ERROR, e.getCause.getMessage)
        msgs.+=(new Message("exportmessages.export_failed", Array[String] { e.getMessage() }))
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (pStmt1 != null) pStmt1.close()
      if (rs != null) rs.close()
    }
    (msgs, mdlsExpDone)
  } // end of export control
  
  
  /** Operation to Export Control for MDLS/STORE */
  def exportControlBBXDDSDForPreOrder(filterEnty: SCFilterEntity, exportType: Int, cycle: Int, con: Connection,isvto:Boolean=false): (ListBuffer[Message], Boolean) = {
    var pStmt: PreparedStatement = null
    var pStmt1: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val msgs = ListBuffer[Message]()
    var mdlsExpDone = true
    var addExport = true
    var isZeroStatusExist = false
    val param = if (exportType >= 7 && exportType != 20 ) new String(" AND status = 1 ") else new String("")
    val exportControlQuery = getExpControlId + param

    try {
      log.debug("ExportControl" + exportControlQuery)
      pStmt = con.prepareStatement(exportControlQuery)
      pStmt.setDate(1, DateUtil.toSqlDate(filterEnty.deliveryDate))
      pStmt.setDate(2, DateUtil.toSqlDate(filterEnty.ordDate))
      pStmt.setInt(3, exportType)
      pStmt.setInt(4, cycle)
      pStmt.setInt(5, RootApp.vl_HierLfd)
      pStmt.setLong(6, filterEnty.projectID)

      

      rs = pStmt.executeQuery()

      while (rs.next()) {
        if (rs.getInt("ecId") != 0 && addExport) {
          addExport = false
          //Meldung wenn Export aus Supplier Assignment (exportType: 1, 4 (<7))
          if(rs.getInt("status") ==0) isZeroStatusExist = true
          else if (rs.getInt("status") != 0 && rs.getInt("status") != 1) {
            addExport = true
          }
        }
      }
      if (addExport) {

        val ec_Id = getExportControl_id(con)
        pStmt1 = con.prepareStatement(insertExportSterungQuery)
        log.debug("ExportControl" + insertExportSterungQuery)
        var expStatus =  getSterungTableStatus(filterEnty.puar, exportType, con)
        if (expStatus == 6) mdlsExpDone = false
        expStatus= if(isvto)RootAppConstants.EXPORTCONTROL_STATUS_WAITING   else  expStatus
        if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue() && (filterEnty.isBBXDDSDSupplier==true) && !isvto)expStatus = RootAppConstants.EXPORTCONTROL_STATUS_PREPARED else if(exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue()) expStatus = RootAppConstants.EXPORTCONTROL_STATUS_WAITING


        pStmt1.setInt(1, ec_Id) // ediD
        pStmt1.setDate(2, DateUtil.toSqlDate(filterEnty.ordDate))
        pStmt1.setDate(3, DateUtil.toSqlDate(filterEnty.deliveryDate))
        pStmt1.setInt(4, expStatus)
        pStmt1.setInt(5, cycle)
        pStmt1.setInt(6, exportType)
        pStmt1.setLong(7, filterEnty.projectID)
        pStmt1.setInt(8, RootApp.vl_HierLfd)
        pStmt1.setString(9, UFMUtils.trim(filterEnty.userID, 12))
        pStmt1.setString(10, UFMUtils.trim(filterEnty.userID, 12))

        filterEnty.selStGroupId.nonEmpty match {
          case true => pStmt1.setInt(11, filterEnty.selStGroupId.toInt)
          case _ => pStmt1.setNull(11, Types.INTEGER)
        }
        pStmt1.executeUpdate()
      } else if (!addExport && isZeroStatusExist) {
        var expStatus =  getSterungTableStatus(filterEnty.puar, exportType, con)
        expStatus= if(isvto)RootAppConstants.EXPORTCONTROL_STATUS_WAITING   else  expStatus     
        if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue() && (filterEnty.isBBXDDSDSupplier == true) && !isvto) expStatus = RootAppConstants.EXPORTCONTROL_STATUS_PREPARED
        else if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue()) expStatus = RootAppConstants.EXPORTCONTROL_STATUS_WAITING
        log.debug("updateExpControlId" + updateExpControlId)
        pStmt = con.prepareStatement(updateExpControlId)
        pStmt.setInt(1, expStatus)
        pStmt.setDate(2, DateUtil.toSqlDate(filterEnty.deliveryDate))
        pStmt.setDate(3, DateUtil.toSqlDate(filterEnty.ordDate))
        pStmt.setInt(4, exportType)
        pStmt.setInt(5, cycle)
        pStmt.setInt(6, RootApp.vl_HierLfd)
        pStmt.setLong(7, filterEnty.projectID)

        pStmt.executeUpdate()
      }

    } catch {
      case e: Exception => {
        val msgType = exportType match {
          case RootAppConstants.IF_105_MDLSORDER_BBXD => "EXP_105_BBXD"
          case RootAppConstants.IF_153_STOREORDER_BBXD => "EXP_153_BBXD"
          case RootAppConstants.IF_PRICEUPDATE => "PRICEUPDATE_EXP"
          case RootAppConstants.IF_105_MDLSORDER_RUSH => "EXP_105_RUSH"
          case RootAppConstants.IF_153_STOREORDER_RUSH => "EXP_153_RUSH"
          case RootAppConstants.IF_105_MDLSORDER_PRED => "EXP_105_PRED"
        }
        writeInMsgTable(con, msgType, e.getMessage, RootAppConstants.PRIORITY_ERROR, e.getCause.getMessage)
        msgs.+=(new Message("exportmessages.export_failed", Array[String] { e.getMessage() }))
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (pStmt1 != null) pStmt1.close()
      if (rs != null) rs.close()
    }
    (msgs, mdlsExpDone)
  } // end of export control
  
  /** Operation to Export Control for MDLS/STORE */
  def checkExportControl(filterEnty: SCFilterEntity, isInsertReq:Boolean = false): (Boolean, Boolean) = {
    var pStmt: PreparedStatement = null
    var pStmt1: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val msgs = ListBuffer[Message]()
    var mdlsExpDone = false
    var storeExpDone = false
    var isExported = false
    var isZeroStatusExist = false
    //val param = if (exportType >= 7 && exportType != 20 ) new String(" AND status = 1 ") else new String("")
    val exportControlQuery = getExpControlId 
    val ordTypList = if(filterEnty.isBBXDDSDSupplier) List(RootAppConstants.IF_153_STOREORDER_BBXD_DSD) 
    else List(RootAppConstants.IF_153_STOREORDER_BBXD,RootAppConstants.IF_105_MDLSORDER_BBXD)
    val con = RootApp.datasource.getConnection
    try {
      ordTypList.foreach{exportType => {
      log.debug("ExportControl" + exportControlQuery)
      pStmt = con.prepareStatement(exportControlQuery)
      pStmt.setDate(1, DateUtil.toSqlDate(filterEnty.deliveryDate))
      pStmt.setDate(2, DateUtil.toSqlDate(filterEnty.ordDate))
      pStmt.setInt(3, exportType)
      pStmt.setInt(4, filterEnty.cutoffTime.toInt)
      pStmt.setInt(5, RootApp.vl_HierLfd)
      pStmt.setLong(6, filterEnty.projectID)

     

      rs = pStmt.executeQuery()

      while (rs.next()) {
        if (rs.getInt("ecId") != 0 && !isExported) {
          isExported = true
          if(rs.getInt("status") ==0) isZeroStatusExist = true
          if(exportType == RootAppConstants.IF_105_MDLSORDER_BBXD.intValue()) mdlsExpDone = true
          else if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue() || exportType == RootAppConstants.IF_153_STOREORDER_BBXD_DSD) storeExpDone = true
        }
      }
      if (!isExported && isInsertReq) {

        val ec_Id = getExportControl_id(con)
        pStmt1 = con.prepareStatement(insertExportSterungQuery)
        log.debug("ExportControl" + insertExportSterungQuery)
        /*var expStatus = getSterungTableStatus(filterEnty.puar, exportType, con)
        if (expStatus == 6) mdlsExpDone = false
        
        if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue() && (filterEnty.isBBXDDSDSupplier==true))expStatus = RootAppConstants.EXPORTCONTROL_STATUS_PREPARED else if(exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue()) expStatus = RootAppConstants.EXPORTCONTROL_STATUS_WAITING*/


        pStmt1.setInt(1, ec_Id) // ediD
        pStmt1.setDate(2, DateUtil.toSqlDate(filterEnty.ordDate))
        pStmt1.setDate(3, DateUtil.toSqlDate(filterEnty.deliveryDate))
        pStmt1.setInt(4, 0)
        pStmt1.setInt(5, filterEnty.cutoffTime.toInt)
        pStmt1.setInt(6, exportType)
        pStmt1.setLong(7, filterEnty.projectID)
        pStmt1.setInt(8, RootApp.vl_HierLfd)
        pStmt1.setString(9, UFMUtils.trim(filterEnty.userID, 12))
        pStmt1.setString(10, UFMUtils.trim(filterEnty.userID, 12))

        filterEnty.selStGroupId.nonEmpty match {
          case true => pStmt1.setInt(11, filterEnty.selStGroupId.toInt)
          case _ => pStmt1.setNull(11, Types.INTEGER)
        }
        pStmt1.executeUpdate()
      } 
      }}

    } catch {
      case e: Exception => {
        
        msgs.+=(new Message("exportmessages.export_failed", Array[String] { e.getMessage() }))
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (pStmt1 != null) pStmt1.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
     ((mdlsExpDone || storeExpDone),isZeroStatusExist)
  } // end of export control

  /** Delete to Export Control for MDLS/STORE */
  def deleteExportControl(filterEnty: SCFilterEntity) = {
    var pStmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection
    try {

      pStmt = con.prepareStatement(deleteExpControlId)
      pStmt.setDate(1, DateUtil.toSqlDate(filterEnty.deliveryDate))
      pStmt.setDate(2, DateUtil.toSqlDate(filterEnty.ordDate))
      pStmt.setInt(3, filterEnty.cutoffTime.toInt)
      pStmt.setInt(4, RootApp.vl_HierLfd)
      pStmt.setLong(5, filterEnty.projectID)

      pStmt.executeUpdate()
    } catch {
      case e: Exception => {
        log.error("delete export control failed", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
  } // end of deleteExportControl



  def getSterungTableStatus(puar: Int, exportType: Int, con: Connection): Int = {
    val steerungStatus = (exportType == RootAppConstants.IF_105_MDLSORDER_BBXD && RootApp.canHoldMDLSExp == "J") match {
      case true => {
        if (!isExportToMDLSAllow4Puar(puar, con)) RootAppConstants.EXPORTCONTROL_STATUS_WAITING else RootAppConstants.EXPORTCONTROL_STATUS_PREPARED
      }
      case _ => { RootAppConstants.EXPORTCONTROL_STATUS_PREPARED }
    }
    steerungStatus
  }
  /**To check MDLS export is allow or not for this PUAR*/
  def isExportToMDLSAllow4Puar(puar: Int, con: Connection): Boolean = {
    var isExpAllow = true
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      pStmt = con.prepareStatement(isMDLSExpAllow4PuarQry)
      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        if (rs.getInt("ExpAllow") == 1) {
          isExpAllow = false
        }
      }
    } catch {
      case e: Exception => {
        log.error("isExportToMDLSAllow() operation is failed" ,e)
        isExpAllow = true
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    isExpAllow
  }

  /**  Find BBXD RUSH Update Data For  Sel Supplier query of SCBBXDRUSHGlue*/

  def findBBXDRUSHUpdDataForSelSuppWhereClauseQry(forDistributionCenter: Boolean, reqSupName: Boolean, supNrs: String, updMode: String, isFromVTO:Boolean= false) = {
    val updateQuery = new StringBuffer()

    if (forDistributionCenter == true) {
      updateQuery.append(" AND store.hier_lfd = bbxd_order_store.hier_lfd")
      updateQuery.append(" AND TRUNC(sysdate) BETWEEN store.gueltig_ab AND store.gueltig_bis")
    }
   // if ((forDistributionCenter == true && filterEnty.dcNo != 0) || filterEnty.dcNo != 0) updateQuery.append(" AND bbxd_order_store.lager_lief_nr in (" + filterEnty.dcNo + ")")

     val multiDc=if(filterEnty.dcNos!=null && !filterEnty.dcNos.equalsIgnoreCase(""))filterEnty.dcNos.toString().contains(",") else false
          if (!multiDc){
           if ((forDistributionCenter == true && filterEnty.dcNo != 0) || filterEnty.dcNo != 0) updateQuery.append(" AND bbxd_order_store.lager_lief_nr in (" + filterEnty.dcNo + ")")
          }else{
            if (forDistributionCenter == true  ) updateQuery.append(" AND bbxd_order_store.lager_lief_nr in (" + filterEnty.dcNos + ")")
          }
    if (reqSupName == true) updateQuery.append(" AND bbxd_order_supplier.lief_nr = li.lief_nr")

    if (!supNrs.isEmpty() && !supNrs.equals("0") ) updateQuery.append(" AND bbxd_order_supplier.lief_nr  in (" + supNrs + ")")

    if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE)) {
      updateQuery.append(" AND (bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0")
    } else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_QUANTITY)) {
      updateQuery.append(" AND (((bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) = 0")
      updateQuery.append(" AND bbxd_store_distribution_art.letzte_ges_menge > 0)")
      updateQuery.append(" OR ((bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0))")
    } else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE_QUANTITY) && !filterEnty.isReportForAllArticles) {
      updateQuery.append(" AND((bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0")
      updateQuery.append(" OR (((bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) = 0")
      updateQuery.append(" AND bbxd_store_distribution_art.letzte_ges_menge > 0)")
      updateQuery.append(" OR ((bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0)))")
    }

    if (filterEnty.ordNoInCondition != null && !filterEnty.ordNoInCondition.equals("")) updateQuery.append("AND bbxd_order_supplier.bestell_nr IN (" + filterEnty.ordNoInCondition + ")")

    if (filterEnty.ordDate != null)
      updateQuery.append(" AND bbxd_order_store.bestell_dat = \'" + DateUtil.getQueryDate(filterEnty.ordDate) + "\'")
    if (filterEnty.deliveryDate != null && filterEnty.delDateUntil == null)
      updateQuery.append(" AND bbxd_order_supplier.liefer_dat = \'" + DateUtil.getQueryDate(filterEnty.deliveryDate) + "\'")
    else if (filterEnty.deliveryDate != null && filterEnty.delDateUntil != null) {
      updateQuery.append(" AND bbxd_order_supplier.liefer_dat >= \'" + DateUtil.getQueryDate(filterEnty.deliveryDate) + "\'")
      updateQuery.append(" AND bbxd_order_supplier.liefer_dat <= \'" + DateUtil.getQueryDate(filterEnty.delDateUntil) + "\'")
    }

    if (filterEnty.ordType == RootAppConstants.ORDER_TYPE_BBXD_ORDER_UPDATE) {
      updateQuery.append(" AND bbxd_order_supplier.bestell_typ = '" + RootAppConstants.ORDER_TYPE_BBXD_SUPPLIER_ORDER_STRING_UFMPLUS + "'")
      updateQuery.append(" AND bbxd_order_store.bestell_typ =  '" + RootAppConstants.ORDER_TYPE_BBXD_STORE_ORDER_STRING_UFMPLUS + "'")

    } else if (filterEnty.ordType == RootAppConstants.ORDER_TYPE_RUSH_ORDER_UPDATE) {
      updateQuery.append(" AND bbxd_order_supplier.bestell_typ = '" + RootAppConstants.ORDER_TYPE_RUSH_SUPPLIER_ORDER_STRING_UFMPLUS + "'")
      updateQuery.append(" AND bbxd_order_store.bestell_typ =  '" + RootAppConstants.ORDER_TYPE_RUSH_STORE_ORDER_STRING_UFMPLUS + "'")

    }

     updateQuery.append(" AND (NVL(bbxd_store_distribution_art.status, 'NEW') in('")
    if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE)) {
      updateQuery.append(RootAppConstants.STATUS_BBXD_OR_RUSH_ORDER_ART_PRICE_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED + "','" + RootAppConstants.STATUS_PR_QU_UPD)
    } else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_QUANTITY)) {
      updateQuery.append(RootAppConstants.STATUS_BBXD_OR_RUSH_ORDER_ART_QUANTITY_UPDATED + "','" + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_QUANTITY_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED + "','" + RootAppConstants.STATUS_PR_QU_UPD)
    } else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE_QUANTITY) && (filterEnty.isReportForAllArticles || isFromVTO)) {
      updateQuery.append(RootAppConstants.STATUS_BBXD_OR_RUSH_ORDER_ART_PRICE_UPDATED + "','" + RootAppConstants.STATUS_BBXD_OR_RUSH_ORDER_ART_QUANTITY_UPDATED + "','" + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_QUANTITY_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED + "','" + RootAppConstants.STATUS_PR_QU_UPD + "','" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "','" + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED + "','" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_NEW+"','" + RootAppConstants.STATUS_DEL)
    } else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE_QUANTITY)) {
      updateQuery.append(RootAppConstants.STATUS_BBXD_OR_RUSH_ORDER_ART_PRICE_UPDATED + "','" + RootAppConstants.STATUS_BBXD_OR_RUSH_ORDER_ART_QUANTITY_UPDATED + "','" + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_QUANTITY_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED + "','" + RootAppConstants.STATUS_PR_QU_UPD)
    }
    updateQuery.append("')")
    updateQuery.append(" or bbxd_order_supplier.bestell_status IN ('")
    if (filterEnty.ordType == RootAppConstants.ORDER_TYPE_BBXD_ORDER_UPDATE) updateQuery.append(RootAppConstants.STATUS_ORDER_ORDERED + "',")

    updateQuery.append(RootAppConstants.STATUS_ORDER_EXP_MDLS + "','" + RootAppConstants.STATUS_PRE_ORDER_PRE_DEL_UPDATED + "','" + RootAppConstants.STATUS_ORDER_EXP + "','"+RootAppConstants.STATUS_DEL+"','"+ RootAppConstants.STATUS_DAT_UPD + "'))")
     updateQuery.append(" AND bbxd_store_distribution_art.status_export_mdls IN ('")
      updateQuery.append(RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "','"  + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED  + "')")
    
    updateQuery.append(" GROUP BY bbxd_store_distribution_art.projektartikel_xd_id, bbxd_order_supplier.bestell_nr,bbxd_order_supplier.bestell_status, bbxd_store_distribution_art.art_nr, bbxd_store_distribution_art.var, bbxd_store_distribution_art.gebi_nr, bbxd_store_distribution_art.tid_lief,bbxd_order_store.lager_lief_nr, " +
      "bbxd_order_supplier.lief_nr, bbxd_order_store.bestell_dat, bbxd_order_supplier.liefer_dat,bbxd_order_supplier.liefer_dat_letzt ")

    if (reqSupName == true) updateQuery.append(", NVL(li.match_name,'')")
    if (forDistributionCenter == true) updateQuery.append(", store.bname, store.bkz")

    updateQuery.append(" ORDER BY bbxd_order_supplier.bestell_nr, bbxd_order_store.lager_lief_nr")
    updateQuery

  }

  /**Update PreOrder   DistributionOrder of ExportStatus In Conditional Query*/

  def updPreOrdDistEXPStatusInCondQuery(includeNullQuantities: Boolean): StringBuffer = {
    val updateQuery = new StringBuffer()
    if (filterEnty.dcNo != 0) {
      updateQuery.append("AND distributionOrder.lager_lief_nr =" + filterEnty.dcNo)
      updateQuery.append(" AND stockOrder.lager_lief_nr =" + filterEnty.dcNo)
    }
    if (!includeNullQuantities) {
      updateQuery.append(" AND NVL(distributionArticle.akt_menge_1, 0) + NVL(distributionArticle.akt_menge_2, 0) + NVL(distributionArticle.akt_menge_3, 0) + NVL(distributionArticle.akt_menge_4, 0) > 0")
    }
    updateQuery.append(")")

    updateQuery
  }

  /** Update BBXD Export Status Query Head*/
  
/*  def updateBBXDEXPStatusQueryHead(newStatus: String): StringBuffer = {
    val updateQuery = new StringBuffer()
    updateQuery.append("  UPDATE zb_bkz_verteilung  SET ")

    newStatus.trim match {
      case RootAppConstants.STATUS_ORDER_EXP => updateQuery.append(" status_export_store = '" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "' , status_export_mdls ='" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "'")
      case RootAppConstants.STATUS_ORDER_EXP_TD => updateQuery.append(" status_export_store ='" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "'")
      case RootAppConstants.STATUS_ORDER_EXP_MDLS => updateQuery.append(" status_export_mdls ='" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "'")
      case _ => log.debug("No status found")
    }
    updateQuery.append(" WHERE tid IN (")

    updateQuery
  }*/
  
   def updateBBXDEXPStatusQueryHead1(newStatus: String): String = {
    val updateQuery = new StringBuffer()
    updateQuery.append("  UPDATE zb_bkz_verteilung  SET ")
//commented for ufm-319-vto service
//    newStatus.trim match {
//      case RootAppConstants.STATUS_ORDER_EXP => 
//          if(!isVTOService)updateQuery.append(" status_export_store = '" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "' , status_export_mdls ='" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "'")
//            else updateQuery.append(" status_export_store = '" + RootAppConstants.STATUS_WWS + "' , status_export_mdls ='" + RootAppConstants.STATUS_WWS + "'")
//      case RootAppConstants.STATUS_ORDER_EXP_TD => updateQuery.append(" status_export_store ='" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "'")
//      case RootAppConstants.STATUS_ORDER_EXP_MDLS => updateQuery.append(" status_export_mdls ='" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "'")
//      case _ => log.debug("No status found")
//  }
    updateQuery.append(" status_export_store = ? , status_export_mdls = ? ")
    updateQuery.append(",LETZ_AEND_DAT = SYSDATE")
    updateQuery.append(", aend_pers_nr     = ? ")
    updateQuery.append(" WHERE tid_lief  = ? and akt_menge_1 > 0")

    updateQuery.toString()
  }

  /**  Update BBXDEXP Status Query End of SCBBXDRUSHGlue*/

  def updateBBXDEXPStatusQueryEnd(oldStatus: String, newStatus: String, includeNullQuantities: Boolean): StringBuffer = {
    val updateQuery = new StringBuffer()

    // this condition is satisified bcz this query is called if new status is in EXP only and we have maintained as legacy replica. 
    if (oldStatus != null && oldStatus.trim.equals(RootAppConstants.STATUS_ORDER_NEW) && newStatus != null &&
      (newStatus.trim.equals(RootAppConstants.STATUS_ORDER_ORDERED) || newStatus.trim.equals(RootAppConstants.STATUS_ORDER_NOTIFIED))) {
      updateQuery.append(" AND order2_.status IN ('" + RootAppConstants.STATUS_ORDER_NEW
        + "','" + RootAppConstants.STATUS_ORDER_NOTIFIED + "')")
    } else {
      updateQuery.append(" AND order2_.status IN ('" + oldStatus.trim + "')")
    }

    if (!includeNullQuantities) {
      updateQuery.append(" AND (NVL(storeorder1_.akt_menge_1, 0) + NVL(storeorder1_.akt_menge_2, 0) + NVL(storeorder1_.akt_menge_3, 0) + NVL(storeorder1_.akt_menge_4, 0) > 0")
      updateQuery.append(" OR NVL(storeorder3_.soll_menge_1, 0) + NVL(storeorder3_.soll_menge_2, 0) + NVL(storeorder3_.soll_menge_3, 0) + NVL(storeorder3_.soll_menge_4, 0) > 0)")
    }
    updateQuery.append(" ) ")
    updateQuery
  }

  /**Get The Update OM Order EXPStatusInCondition Query of SCBBXDRUSHGlue*/

  def updateOMOrderEXPStatusInConQry(delDate: Date, puar: Int, dcNo: Int, supNo: Long): StringBuffer = {

    val updateQuery = new StringBuffer()

    if (delDate != null) updateQuery.append(" AND rush_order.liefer_dat = \'" + DateUtil.getQueryDate(delDate) + "\'")
    if (puar != 0) updateQuery.append(" AND eksg.eksg =" + puar)
    if (dcNo != 0) updateQuery.append(" AND rush_order.lager_lief_nr =" + dcNo)
    updateQuery.append(" AND rush_order.lief_nr =" + supNo)
    
    updateQuery.append(" AND rush_order.bestell_status IN ('" + RootAppConstants.STATUS_ORDER_NEW + "', '" + RootAppConstants.STATUS_ORDER_NOTIFIED + "')")
    if(filterEnty.parentView=="FILE_UPLOAD_ORDER_MAINTENANCE") updateQuery.append(" AND rush_order.bestell_nr In (" + filterEnty.ordNoInCondition + ")")
    updateQuery.append(")")
    updateQuery
  }

  /**Get OrdNums toUpdRUSHStatusInCondQuery of SCBBXDRUSHGlue*/

  def getOrdNumsToUpdRUSHStatusInCondQuery(oldStatus: String, newStatus: String, includeNullQuantities: Boolean) = {
    val updateQuery = new StringBuffer()

    if (filterEnty.deliveryDate != null) { updateQuery.append(" AND bbxd_order_supplier.liefer_dat =\'" + DateUtil.getQueryDate(filterEnty.deliveryDate) + "\'") }
    if (filterEnty.puar != 0) { updateQuery.append(" AND eksg.eksg = " + filterEnty.puar) }
    if (filterEnty.dcNo != 0) { updateQuery.append(" AND bbxd_order_store.lager_lief_nr = " + filterEnty.dcNo) }

    if (oldStatus != null && oldStatus.trim.equals(RootAppConstants.STATUS_ORDER_NEW) && newStatus != null &&
      (newStatus.trim.equals(RootAppConstants.STATUS_ORDER_ORDERED) || newStatus.trim().equals(RootAppConstants.STATUS_ORDER_EXP) || newStatus.trim.equals(RootAppConstants.STATUS_ORDER_NOTIFIED))) {
      updateQuery.append(" AND bbxd_order_supplier.bestell_status IN ('" + RootAppConstants.STATUS_ORDER_NEW + "','" + RootAppConstants.STATUS_ORDER_NOTIFIED + "')")
    } else {
      updateQuery.append(" AND bbxd_order_supplier.bestell_status IN ('" + oldStatus.trim + "')")
    }
    if (!includeNullQuantities) {
      updateQuery.append(" AND (NVL(bbxd_store_distribution_art.akt_menge_1, 0) + NVL(bbxd_store_distribution_art.akt_menge_2, 0) + NVL(bbxd_store_distribution_art.akt_menge_3, 0)+ NVL(bbxd_store_distribution_art.akt_menge_4, 0)) > 0 ")
    }

     if (filterEnty.parentView=="FILE_UPLOAD_ORDER_MAINTENANCE") {
      updateQuery.append("AND bbxd_order_supplier.bestell_nr In (" + filterEnty.ordNoInCondition + ")")
      }
    updateQuery
  }

  /**
   * Query to fetch BBXD, RUSH Order data for selected PAXD Supplier
   */
  //temporarily passed parameters (these should be retrieved from the entity)
  def getBBXDRUSHOrdDataForSelPAXDSuplrQry(ordType: Int, suplrNumb: Long, selProjID: Long, ordDate: Date,
    delDate: Date, ordCycle: Long, slHierLfd: Long, country: String, puar: Int, dcNumb: Long) = {

    var params = ""
    (ordCycle == 0 || (ordCycle != 0 && ordCycle.intValue() == 3)) match {
      case true => params.+=(" AND (bbxd_order_store.erste_zweite_lief_kz = 1 OR bbxd_order_store.erste_zweite_lief_kz = 2) ")
      case false => params.+=(" AND bbxd_order_store.erste_zweite_lief_kz = ? ")
    }
    if (selProjID != 0)
      params.+=(" AND bbxd_order_supplier.projekt_xd_id = ? ")
    if (delDate != null)
      params.+=(" AND bbxd_order_supplier.liefer_dat = ? ")
    if (puar != 0)
      params.+=(" AND eksg.eksg = ? ")
    if (dcNumb != 0)
      params.+=(" AND bbxd_order_store.lager_lief_nr = ? ")
      
    if (filterEnty.isFromPreOrder==true) {
      params.+=(" AND bbxd_order_supplier.markt_bestell_xd_id= ' " + filterEnty.preOrderID + "'")
           
    } 

    """SELECT DISTINCT
     bbxd_order_store.lager_lief_nr,
     bbxd_order_supplier.bestell_nr,
     bbxd_store_distribution_art.subsys_art_nr,
     bbxd_store_distribution_art.art_nr,
     bbxd_store_distribution_art.var,
     bbxd_store_distribution_art.gebi_nr,
     SUM(bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4),
     MAX(bbxd_order_supplier_art.ek_preis_eur) ek_preis_eur,
     bbxd_order_store.hier_lfd,
     store.bkz,
     store.bname,
     bbxd_store_distribution_art.miab_menge,
     bbxd_store_distribution_art.vielfach_kz,
     store.bkz,
         (   case  bbxd_order_supplier.bestell_typ 
               when '""" + RUSU_TYP + """' then 
         decode( bbxd_order_supplier.status,'""" + STATUS_MLAND + """','""" + MLAND_TYP_UI + """'
               ,'""" + STATUS_ILAND + """' ,'""" + ISLAND_TYP_UI + """',bbxd_order_supplier.status   )  

               when '""" + BBSU_TYP + """'then
               decode( bbxd_order_supplier.status,null,'""" + MLAND_TYP_UI + """'
               , '""" + ISLAND_TYP_UI + """'  )  
               else bbxd_order_supplier.status  
               end
            )as splitType ,
     MAX(bbxd_order_supplier_art.mrp) mrp,
     MAX(bbxd_order_supplier_art.STSTZ) STSTZ ,
     MAX(bbxd_order_supplier_art.EK_MWST) ek_mwst ,
     MAX(bbxd_order_supplier_art.HSN) hsn,
     MAX(bbxd_order_supplier_art.CGST) cgst,
     MAX(bbxd_order_supplier_art.SGST) sgst,
     MAX(bbxd_order_supplier_art.CESS) cess,
    
     MAX(bbxd_order_supplier_art.IGST) igst,
     bbxd_order_supplier.tid tid
               
     FROM
     zb_bestellung bbxd_order_store,
     zb_bestellung bbxd_order_supplier, 
     zb_bkz_verteilung bbxd_store_distribution_art,
     zb_rt_bkz2_view store,
     zb_projekte_xd proj,
     zb_eksg_xd eksg,
       (SELECT tid,
     ek_preis_eur,projektartikel_xd_id,
    MRP ,
    STSTZ ,
    EK_MWST ,
    HSN ,
    CGST ,
    SGST ,
    CESS ,
    IGST
  FROM zb_lief_bestellung
  ) bbxd_order_supplier_art

     WHERE
     bbxd_order_store.tid = bbxd_store_distribution_art.tid
      AND bbxd_order_supplier_art.tid=bbxd_order_supplier.tid
     AND bbxd_order_supplier.tid(+) = bbxd_store_distribution_art.tid_lief
     AND bbxd_store_distribution_art.projektartikel_xd_id=bbxd_order_supplier_art.projektartikel_xd_id

     AND store.hier_lfd = bbxd_order_store.hier_lfd
     AND TRUNC(sysdate) BETWEEN store.gueltig_ab AND store.gueltig_bis
     AND bbxd_order_supplier.projekt_xd_id = proj.projekt_xd_id
     AND proj.eksg_xd_id = eksg.eksg_xd_id
     AND bbxd_order_store.bestell_dat = ? 
      
        """.concat(params).concat("""
      
       AND bbxd_order_supplier.lief_nr = ? 
       AND (bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0
       AND bbxd_order_supplier.bestell_typ = ? 
       AND bbxd_order_store.bestell_typ = ? 
       AND bbxd_store_distribution_art.status_export_store = ?
       AND bbxd_store_distribution_art.status_export_mdls = ?
       GROUP BY bbxd_order_store.lager_lief_nr, bbxd_order_supplier.bestell_nr, bbxd_store_distribution_art.subsys_art_nr, bbxd_store_distribution_art.art_nr,bbxd_order_supplier.status,
       
       bbxd_store_distribution_art.var, bbxd_store_distribution_art.gebi_nr, bbxd_store_distribution_art.tid_lief, bbxd_order_store.hier_lfd, store.bname, bbxd_store_distribution_art.miab_menge, 
       bbxd_store_distribution_art.vielfach_kz, store.bkz,bbxd_order_supplier.bestell_typ,bbxd_order_supplier.tid
       ORDER BY bbxd_order_supplier.bestell_nr, bbxd_order_store.lager_lief_nr
            """)

  }

  /**
   * Query to fetch BBXD, RUSH Order data for selected Supplier
   */

  //temporarily passed parameters (these should be retrieved from the entity)
  def getBBXDRUSHOrdDataForSelSuplrQry(ordType: Int, suplrNumb: Long, selProjID: Long, ordDate: Date,
    delDate: Date, ordCycle: Long, slHierLfd: Long, country: String, puar: Int, dcNumb: Long, ordNumbsInCond: String) = {

    var params = ""
    (ordCycle == 0 || (ordCycle != 0 && ordCycle.intValue() == 3)) match {
      case true => params.+=(" AND (o.erste_zweite_lief_kz = 1 OR o.erste_zweite_lief_kz = 2) ")
      case false => params.+=(" AND o.erste_zweite_lief_kz = ? ")
    }
    if (selProjID != 0)
      params.+=(" AND o.projekt_xd_id = ? ")
    if (delDate != null)
      params.+=(" AND o.liefer_dat = ? ")
    //if (puar != 0)
    //  params.+=(" AND eksg.eksg = ? ")
    if (dcNumb != 0)
      params.+=(" AND o.lager_lief_nr = ? ")

    if (ordType == RootAppConstants.ORD_TYPE_RUSH_ORDER && ordNumbsInCond != null && ordNumbsInCond.trim().compareTo("") != 0) {
      params.+=(" AND o.bestell_nr IN ( " + ordNumbsInCond + " )")
    }
    
    if (filterEnty.isFromPreOrder==true) {
      params.+=(" AND o.markt_bestell_xd_id= ' " + filterEnty.preOrderID + "'")
      
    }

    ordType match {
      case RootAppConstants.ORD_TYPE_BBXD_ORDER => {
        filterEnty.selStGroupId.nonEmpty match {
          case true => params.+=(" AND o.status = '" + filterEnty.selStGroupId + "' ")
          case false => params.+=(" AND o.status is Null")
        }
      }
      case _ => /*nothing to do */
    }
    
    """SELECT   o.lager_lief_nr, o.bestell_nr, oa.art_nr, oa.var, oa.gebi_nr, SUM (sa.akt_menge_1),
         oa.ek_preis_eur price, 
         (CASE o.bestell_typ
            WHEN 'RUSU' THEN DECODE (o.status,
                                     'MLAND', 'MAINLAND',
                                     'ISLAND', 'Split Group',
                                     o.status
                                    )
            WHEN 'BBSU' THEN DECODE (o.status, NULL, 'MAINLAND', 'Split Group')
          END
        
         ) AS splittype, oa.mrp, oa.ststz, oa.hsn, oa.cgst, oa.sgst, oa.igst, oa.cess, o.tid
    FROM zb_bestellung o, zb_lief_bestellung oa, zb_bkz_verteilung sa
   WHERE o.tid = oa.tid
     AND sa.tid_lief = o.tid
     AND sa.projektartikel_xd_id = oa.projektartikel_xd_id
     AND sa.akt_menge_1 > 0
     AND o.bestell_dat =?
    
    """.concat(params).concat("""
    AND o.lief_nr = ?
    AND o.bestell_typ = ?
    AND sa.status_export_mdls = ? 
    
    GROUP BY o.bestell_typ, o.lager_lief_nr, o.bestell_nr, oa.art_nr, oa.var, oa.gebi_nr, oa.ek_preis_eur,oa.mrp, oa.ststz, oa.hsn, oa.cgst, oa.sgst, oa.igst, oa.cess,o.status, o.tid
    ORDER BY  o.bestell_nr, o.lager_lief_nr
    """)
  }

  /**  Get NBP On Orders For Suppliers Query */

  def getNBPOnOrdsForSuplrsQry(dbLink: String, suplrNo: Long, slHierNumb: Long, ordDate: Date) = {

    var params = ""
    /*if (dbLink != null && "".compareTo(dbLink) != 0)
      params.+=(" dbLink")*/
    if (ordDate != null)
      params.+=(" AND TRUNC(?) BETWEEN best.gueltig_ab AND best.gueltig_bis")
    if (slHierNumb != 0)
      params.+=(" AND best.hier_lfd IN (0, ?)")
    if (suplrNo != 0)
      params.+=(" AND best.lief_nr IN (?)")
    """SELECT DISTINCT lief_nr, NVL(druck_reke_vl, druck_reke_vl0) druck_reke 
         FROM (
         SELECT best.lief_nr, best.hier_lfd, NVL(best.druck_reke, 0) druck_reke_vl0, 
            LEAD (NVL(best.druck_reke, 0), 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) druck_reke_vl,
            LAG (best.hier_lfd, 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) previous_vl,
            LEAD (best.hier_lfd, 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) next_vl
           FROM li_bestell --dbLink
         best WHERE
             1=1
             AND best.lts_nr = 1
          """.concat(params).concat(
      """ 
           ) best2
           WHERE (best2.hier_lfd = 0 OR best2.hier_lfd = """) + slHierNumb + """)
           AND previous_vl IS NULL
           ORDER BY lief_nr
    """
  }

  /**Get The Database Link MD Query*/

  def getDbLinkMDQuery(slHierNumb: Long, ordDate: Date) = {
    var params = ""
    if (slHierNumb != 0 && ordDate != null)
      params.+=(" AND vl.hier_lfd = ? AND TRUNC(?) BETWEEN vl.gueltig_ab AND vl.gueltig_bis ")

    """SELECT zb010k01.get_dblink_md( 
          (SELECT vl.vl from rt_vl2 vl 
           WHERE 1=1 """.concat(params).concat(""") 
        ) db_link FROM dual
      """)
  }

  /**  Find updated query for BBXD and RUSH Data For Supplier Query*/

  def findBBXDRUSHUpdDataForSelSuppQuery(forDistributionCenter: Boolean, requestSupplierName: Boolean) = {
    val updateQuery = new StringBuffer()

    updateQuery.append(""" SELECT DISTINCT
                     bbxd_order_supplier.bestell_status as ordStatus,
                     bbxd_order_store.lager_lief_nr as dcNr,
                     bbxd_order_supplier.bestell_nr as ordNr,
                     bbxd_store_distribution_art.art_nr as artNr,
                     bbxd_store_distribution_art.var as var,
                     bbxd_store_distribution_art.gebi_nr as gebi,
                     SUM(bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4),
                     MAX(bbxd_order_supplier_art.ek_preis_eur) AS price,
                    SUM(bbxd_store_distribution_art.letzte_ges_menge) ,
                     (SELECT DISTINCT bbxd_order_supplier_art.ek_preis_eur_letzt FROM zb_lief_bestellung bbxd_order_supplier_art
                     WHERE bbxd_order_supplier_art.tid = bbxd_store_distribution_art.tid_lief
                     AND bbxd_order_supplier_art.projektartikel_xd_id = bbxd_store_distribution_art.projektartikel_xd_id) AS lastPrice,
                     bbxd_order_supplier.lief_nr as supNr,
                     bbxd_order_store.bestell_dat as ordDay,
                       bbxd_order_supplier.liefer_dat as delDay,
                       bbxd_order_supplier.liefer_dat_letzt as oldDelDay,
                         max(bbxd_order_supplier_art.mrp) mrp,max(bbxd_order_supplier_art.STSTZ) STSTZ,max(bbxd_order_supplier_art.EK_MWST) ek_mwst
                    ,max(bbxd_order_supplier_art.HSN) hsn,max(bbxd_order_supplier_art.CGST) cgst,max(bbxd_order_supplier_art.SGST) sgst,
                     max(bbxd_order_supplier_art.CESS) cess,max(bbxd_order_supplier_art.IGST) igst """)

    if (forDistributionCenter == true) updateQuery.append(", store.bname as strName, store.bkz as strNr ")
    if (requestSupplierName == true) updateQuery.append(", NVL(li.match_name,'') as supName ")

    updateQuery.append("""
                   FROM 
                   zb_bestellung bbxd_order_store,
                   zb_bestellung bbxd_order_supplier, 
                   zb_bkz_verteilung bbxd_store_distribution_art,
                   zb_projekte_xd proj,
                   zb_eksg_xd eksg,
                   zb_projekte_vl_xd proj_vl,
                   zb_vl vl,
                   (SELECT tid,
                   projektartikel_xd_id,
                   ek_preis_eur ,
                   MRP ,
                   STSTZ ,
                   EK_MWST ,
                   HSN ,
                   CGST ,
                   SGST ,
                   CESS ,
                   IGST
                   FROM zb_lief_bestellung
                    ) bbxd_order_supplier_art
                   """)

    if (requestSupplierName == true) updateQuery.append(", li_lieferant li")
    if (forDistributionCenter == true) updateQuery.append(" , zb_rt_bkz2_view store")

    updateQuery.append("""
                      WHERE
                     bbxd_order_store.tid = bbxd_store_distribution_art.tid
                   AND bbxd_order_supplier.tid(+) = bbxd_store_distribution_art.tid_lief
                   AND bbxd_order_supplier_art.TID=bbxd_store_distribution_art.tid_lief
                   AND bbxd_order_supplier_art.projektartikel_xd_id = bbxd_store_distribution_art.projektartikel_xd_id
                   AND bbxd_order_supplier.projekt_xd_id = proj.projekt_xd_id
                   AND proj.eksg_xd_id = eksg.eksg_xd_id
                   AND bbxd_order_store.projekt_vl_xd_id = proj_vl.projekt_vl_xd_id
                   AND proj_vl.vl_id = vl.vl_id     
                   AND vl.hier_lfd = ?
                   AND eksg.eksg = ?   """)

    updateQuery
  }

  /**Order Article Quantity DataHead Query*/

  def orderArtQtyDataHeadQuery(forDistributionCenter: Boolean) = {
    val updateQuery = new StringBuffer()

    updateQuery.append(""" SELECT DISTINCT
                       bbxd_store_distribution_art.status as artStatus,
                       bbxd_store_distribution_art.art_nr as artNr,
                     bbxd_store_distribution_art.var as var,
                     bbxd_store_distribution_art.gebi_nr as gebi,
                      bbxd_order_supplier.bestell_nr as ordNum,
                     SUM(bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) as qty,
                    sum((case when  (bbxd_store_distribution_art.status= 'QU_UPD' or bbxd_store_distribution_art.status= 'PR_QU_UPD' ) then nvl(bbxd_store_distribution_art.letzte_ges_menge,0) when  (bbxd_store_distribution_art.status= 'PRE_DEL' or bbxd_store_distribution_art.status= 'DEL'  ) then nvl(bbxd_store_distribution_art.letzte_ges_menge,0) when ( bbxd_store_distribution_art.status= 'EXP' ) 
                      then bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4 when (bbxd_store_distribution_art.status is null  ) then bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4 end)) as oldQty,
                      (case  when (trunc(bbxd_order_store.liefer_dat) = trunc(bbxd_order_supplier.liefer_dat))  then 0 else  1 end) isOldRecord""")

    if (forDistributionCenter == true) updateQuery.append(", store.bkz as strNr")

    updateQuery.append(""" FROM 
               zb_bestellung bbxd_order_store,
               zb_bestellung bbxd_order_supplier, 
               zb_bkz_verteilung bbxd_store_distribution_art,
               zb_projekte_xd proj,
               zb_eksg_xd eksg,
               zb_projekte_vl_xd proj_vl,
               zb_vl vl""")

    if (forDistributionCenter == true) updateQuery.append(" , zb_rt_bkz2_view store")

    updateQuery.append(""" WHERE
                   bbxd_order_store.tid = bbxd_store_distribution_art.tid
                 AND bbxd_order_supplier.tid(+) = bbxd_store_distribution_art.tid_lief
                 AND bbxd_order_supplier.projekt_xd_id = proj.projekt_xd_id
                 AND proj.eksg_xd_id = eksg.eksg_xd_id
                 AND bbxd_order_store.projekt_vl_xd_id = proj_vl.projekt_vl_xd_id
                 AND proj_vl.vl_id = vl.vl_id   
                   AND vl.hier_lfd = ?
                   AND eksg.eksg = ? """)
    updateQuery
  }

  /**  Order Article Quantity Data where claues is passed*/

  def orderArtQtyDataWhereClause(forDistributionCenter: Boolean, supNrs: String, updMode: String) = {

    val updateQuery = new StringBuffer()

    if (forDistributionCenter == true) {
      updateQuery.append(" AND store.hier_lfd = bbxd_order_store.hier_lfd")
      updateQuery.append(" AND TRUNC(sysdate) BETWEEN store.gueltig_ab AND store.gueltig_bis")
    }
   // if ((forDistributionCenter == true && filterEnty.dcNo != 0) || filterEnty.dcNo != 0) updateQuery.append(" AND bbxd_order_store.lager_lief_nr in (" + filterEnty.dcNos + ")")

     val multiDc=if(filterEnty.dcNos!=null && !filterEnty.dcNos.equalsIgnoreCase(""))filterEnty.dcNos.toString().contains(",") else false
          if (!multiDc){
           if ((forDistributionCenter == true && filterEnty.dcNo != 0) || filterEnty.dcNo != 0) updateQuery.append(" AND bbxd_order_store.lager_lief_nr in (" + filterEnty.dcNo + ")")
          }else{
            if (forDistributionCenter == true  ) updateQuery.append(" AND bbxd_order_store.lager_lief_nr in (" + filterEnty.dcNos + ")")
          }
    
    if (!supNrs.isEmpty()&& !supNrs.equals("0") ) updateQuery.append("AND bbxd_order_supplier.lief_nr  in (" + supNrs + ")")

    if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE)) {
      updateQuery.append(" AND (bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0")
    } else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_QUANTITY)) {
      updateQuery.append(" AND (((bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) = 0")
      updateQuery.append(" AND bbxd_store_distribution_art.letzte_ges_menge > 0)")
      updateQuery.append(" OR ((bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0))")
    } else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE_QUANTITY) && !filterEnty.isReportForAllArticles) {
      updateQuery.append(" AND ( (bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0")
      updateQuery.append(" OR (((bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) = 0")
      updateQuery.append(" AND bbxd_store_distribution_art.letzte_ges_menge > 0)")
      updateQuery.append(" OR ((bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0)))")
    }

    if (filterEnty.ordNoInCondition != null && !filterEnty.ordNoInCondition.equals("")) updateQuery.append("AND bbxd_order_supplier.bestell_nr IN (" + filterEnty.ordNoInCondition + ")")

    if (filterEnty.ordDate != null)
      updateQuery.append(" AND bbxd_order_store.bestell_dat = \'" + DateUtil.getQueryDate(filterEnty.ordDate) + "\'")
    if (filterEnty.deliveryDate != null && filterEnty.delDateUntil == null)
      updateQuery.append(" AND bbxd_order_supplier.liefer_dat = \'" + DateUtil.getQueryDate(filterEnty.deliveryDate) + "\'")
    else if (filterEnty.deliveryDate != null && filterEnty.delDateUntil != null) {
      updateQuery.append(" AND bbxd_order_supplier.liefer_dat >= \'" + DateUtil.getQueryDate(filterEnty.deliveryDate) + "\'")
      updateQuery.append(" AND bbxd_order_supplier.liefer_dat <= \'" + DateUtil.getQueryDate(filterEnty.delDateUntil) + "\'")
    }

    if (filterEnty.ordType == RootAppConstants.ORDER_TYPE_BBXD_ORDER_UPDATE) {
      updateQuery.append(" AND bbxd_order_supplier.bestell_typ = '" + RootAppConstants.ORDER_TYPE_BBXD_SUPPLIER_ORDER_STRING_UFMPLUS + "'")
      updateQuery.append(" AND bbxd_order_store.bestell_typ =  '" + RootAppConstants.ORDER_TYPE_BBXD_STORE_ORDER_STRING_UFMPLUS + "'")

    } else if (filterEnty.ordType == RootAppConstants.ORDER_TYPE_RUSH_ORDER_UPDATE) {
      updateQuery.append(" AND bbxd_order_supplier.bestell_typ = '" + RootAppConstants.ORDER_TYPE_RUSH_SUPPLIER_ORDER_STRING_UFMPLUS + "'")
      updateQuery.append(" AND bbxd_order_store.bestell_typ =  '" + RootAppConstants.ORDER_TYPE_RUSH_STORE_ORDER_STRING_UFMPLUS + "'")

    }

    updateQuery.append(" AND bbxd_order_supplier.bestell_status IN ('")
    if (filterEnty.ordType == RootAppConstants.ORDER_TYPE_BBXD_ORDER_UPDATE) updateQuery.append(RootAppConstants.STATUS_ORDER_ORDERED + "',")

    updateQuery.append(RootAppConstants.STATUS_ORDER_EXP_MDLS + "','" + RootAppConstants.STATUS_PRE_ORDER_PRE_DEL_UPDATED + "','" + RootAppConstants.STATUS_ORDER_EXP + "','" + RootAppConstants.STATUS_DAT_UPD + "','" + RootAppConstants.STATUS_DEL +"')")
    
    updateQuery.append(" AND bbxd_store_distribution_art.status_export_mdls IN ('")
    updateQuery.append(RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "','"  + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED  + "')")
    
    updateQuery.append(" GROUP BY bbxd_store_distribution_art.status,bbxd_store_distribution_art.art_nr, bbxd_store_distribution_art.var, bbxd_store_distribution_art.gebi_nr, bbxd_store_distribution_art.tid_lief, bbxd_order_supplier.bestell_nr, bbxd_order_store.liefer_dat, bbxd_order_supplier.liefer_dat ")

    if (forDistributionCenter == true) updateQuery.append(", store.bkz")

    updateQuery.append(" ORDER BY bbxd_store_distribution_art.status,bbxd_store_distribution_art.art_nr, bbxd_store_distribution_art.var, bbxd_store_distribution_art.gebi_nr")
    updateQuery

  }

  /**  Exported Price for Updated Pre Order*/

  /**  Exported Control Query*/

  def expControlQry(expType: Int) = {
    """SELECT esx.T_EXPORT_STEUERUNG_XD_ID
     FROM zb_t_export_steuerung_xd esx
     WHERE esx.liefer_dat = ?
     AND esx.bestell_dat = ?
     AND esx.exp_typ = ?
     AND esx.erste_zweite_lief_kz = ?
     AND esx.vl_hier_lfd = ?
     AND esx.project_xd_id = ?
     AND esx.eksg = ?
     AND esx.lief_nr = ?
     AND esx.lager_lief_nr = ? 
    """.concat(if (expType != 0 && expType >= 7) " AND esx.status = 1" else "")
  }

  /**Exported Quantity for Updated BBXD Order*/

  def expUpdBBXD(con: Connection, ordArtEntities: ListBuffer[OrderArticleEntity]) = {
    if (ordArtEntities != null && ordArtEntities.size > 0)
      expOrdChanges(con, ordArtEntities.groupBy(oaEnty => oaEnty.orderNumber).keySet)
  }

  def updStatus4WS(con: Connection, ordArtEntities: ListBuffer[OrderArticleEntity])={
    if (ordArtEntities != null && !ordArtEntities.isEmpty)
      updateStatus4XDoc(con, ordArtEntities.groupBy(oaEnty => oaEnty.orderNumber).keySet)
  }
  /**
   * update the orders with flag to be identified by VTO-WS as the orders are updated in OM(EX:QU_UPD,PR_UPD etc) & sent out to supplier from application 
   */
  def updateStatus4XDoc(con: Connection, ordNumbs: Set[JBigDecimal]) {
      var pstmt: PreparedStatement = null
      var pStmtHead: PreparedStatement = null
      var result=0
    try {
      pstmt = con.prepareStatement(updStatus4WS)
      pStmtHead = con.prepareStatement(updateHeadStatus)
      ordNumbs.foreach(ordNo => {
        
        pstmt.setBigDecimal(1, ordNo)
        result =pstmt.executeUpdate()
        pStmtHead.setBigDecimal(1, ordNo)
        result =pStmtHead.executeUpdate()
        
       if(result==1)log.info("update updateStatus4XDoc is done:"+ordNo) else log.info("update updateStatus4XDoc is not done:"+ordNo)
      })
    } catch {
      case e: Exception => log.error("Status update updateStatus4XDoc Failed" ,e)
    } finally {
      if (pstmt != null) pstmt.close()
      if (pStmtHead != null) pStmtHead.close()
    }
  }
  
  
  /**Export Updated Quantity for pre Distribution query*/
  def expQtyUpdPREDQry = {

    var params = ""
    if (filterEnty.supNo != 0)
      params += (" AND o.lief_nr = ? ")
    if (filterEnty.ordDate != null)
      params += (" AND s.bestell_dat = TRUNC(?) ")
    if (filterEnty.deliveryDate != null && filterEnty.delDateUntil == null)
      params += (" AND s.liefer_dat = TRUNC(?) ")
    else if (filterEnty.deliveryDate != null && filterEnty.delDateUntil != null)
      params += (" AND s.liefer_dat >= TRUNC(?) AND s.liefer_dat <= TRUNC(?) ")
    if (filterEnty.dcNo != 0) {
      params += ("  AND s.lager_lief_nr = ? AND o.lager_lief_nr = ? ")
    }
    """SELECT DISTINCT o.bestell_nr 
     FROM 
     zb_bestellung s,
     zb_bkz_verteilung sa,
     zb_bestellung o,
     zb_lief_bestellung oa,   
     zb_projektartikel_xd projectArticle,
     zb_projekte_xd project,
     zb_eksg_xd eksg,
     zb_projekte_vl_xd proj_vl,
     zb_vl vl
     WHERE 
     s.tid = sa.tid 
     AND o.tid = oa.tid
     AND oa.tid = sa.tid_lief 
     AND oa.projektartikel_xd_id = sa.projektartikel_xd_id 
     AND projectArticle.projektartikel_xd_id = sa.projektartikel_xd_id 
     AND eksg.eksg_xd_id = project.eksg_xd_id 
     AND project.projekt_xd_id = projectArticle.projekt_xd_id 
     AND o.projekt_vl_xd_id = proj_vl.projekt_vl_xd_id
     AND vl.vl_id = proj_vl.vl_id
     AND o.bestell_typ = '""" + RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS + """'
     AND vl.hier_lfd = ?
     AND eksg.eksg = ? 
     
     """.concat(params).concat("""
     AND (s.bestell_typ = '""" + RootAppConstants.ORDER_TYPE_PRE_ORDER_DISTR_STRING + "' OR s.bestell_typ = '" + RootAppConstants.SSSO_TYP + "' OR s.bestell_typ = '" + RootAppConstants.ORDER_TYPE_STOCK_ASSIGN_STRING_UFMPLUS + "' OR (s.bestell_typ = '" + RootAppConstants.ORDER_TYPE_BBXD_STORE_ORDER_STRING_UFMPLUS + """'))
       AND sa.status in('""" + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_QUANTITY_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "','" + RootAppConstants.STATUS_DAT_UPD + "', '" + RootAppConstants.STATUS_PRE_ORDER_PRE_DEL_UPDATED + """' )
       AND sa.status_export_store in('""" + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED + "','" + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORT_PREPARED + """')
       AND sa.status_export_mdls in('""" + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED + "','" + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORT_PREPARED + """')""")
  }

  /**BBXD Order Updated based on the Conditions*/
  def getClauseForBBXDOrderUpdate(includeNullQuantities: Boolean, orderType: Int): StringBuffer = {
    val queryString = new StringBuffer()
    if (filterEnty.ordDate != null)
      queryString.append(" AND bbxd_order_store.bestell_dat = \'" + DateUtil.getQueryDate(filterEnty.ordDate) + "\'")
    if (filterEnty.deliveryDate != null && filterEnty.delDateUntil == null)
      queryString.append(" AND bbxd_order_store.liefer_dat = \'" + DateUtil.getQueryDate(filterEnty.deliveryDate) + "\'")
    else if (filterEnty.deliveryDate != null && filterEnty.delDateUntil != null)
      queryString.append(" AND bbxd_order_store.liefer_dat >= \'" + DateUtil.getQueryDate(filterEnty.deliveryDate) + "\' AND bbxd_order_store.liefer_dat <= \'" + DateUtil.getQueryDate(filterEnty.delDateUntil) + "\'")
    if (filterEnty.dcNo != 0)
      queryString.append(" AND bbxd_order_store.lager_lief_nr = " + filterEnty.dcNo)

    queryString.append(" AND bbxd_order_store.bestell_typ = ?")
    queryString.append(" AND bbxd_store_distribution_art.status = ?")
    queryString.append(" AND bbxd_order_store.bestell_status IN ('")

    if (orderType == RootAppConstants.ORDER_TYPE_BBXD_ORDER_UPDATE) {
      queryString.append(RootAppConstants.STATUS_ORDER_ORDERED)
      queryString.append("','")
    }
    queryString.append(RootAppConstants.STATUS_ORDER_EXP_MDLS)
    queryString.append("','")
    queryString.append(RootAppConstants.STATUS_ORDER_EXP)
    queryString.append("')")

    if (!includeNullQuantities) {
      queryString.append(" AND NVL(bbxd_store_distribution_art.akt_menge_1, 0) + NVL(bbxd_store_distribution_art.akt_menge_2, 0) + NVL(bbxd_store_distribution_art.akt_menge_3, 0) + NVL(bbxd_store_distribution_art.akt_menge_4, 0) > 0 ");
    }
    queryString.append(" ) ")
    queryString.append(" AND bkz.status = ?")

    queryString
  } //end of getClauseForBBXDOrderUpdate

  /**Pre Order Distubtion Update bases Different Conditions*/
  def getClauseForPreOrderDistUpdate(includeNullQuantities: Boolean, suplrNo: Long): StringBuffer = {
    val queryString = new StringBuffer()
    if (suplrNo != 0)
      queryString.append(" AND stockOrder.lief_nr = " + suplrNo)
    if (filterEnty.ordDate != null)
      queryString.append(" AND distributionOrder.bestell_dat = TRUNC(" + filterEnty.ordDate + ")")
    if (filterEnty.deliveryDate != null && filterEnty.delDateUntil == null)
      queryString.append(" AND distributionOrder.liefer_dat = TRUNC(" + filterEnty.deliveryDate + ")")
    else if (filterEnty.deliveryDate != null && filterEnty.delDateUntil != null)
      queryString.append(" AND distributionOrder.liefer_dat >= TRUNC(" + filterEnty.deliveryDate + ") AND distributionOrder.liefer_dat <= TRUNC(" + filterEnty.delDateUntil + ") ")
    if (filterEnty.dcNo != 0) {
      queryString.append(" AND distributionOrder.lager_lief_nr = " + filterEnty.dcNo)
      queryString.append(" AND stockOrder.lager_lief_nr = " + filterEnty.dcNo)
    }

    queryString.append(" AND (distributionOrder.bestell_typ = '")
    queryString.append(RootAppConstants.ORDER_TYPE_PRE_ORDER_DISTR_STRING)
    queryString.append("'")
    queryString.append(" OR distributionOrder.bestell_typ = '")
    queryString.append(RootAppConstants.ORDER_TYPE_STOCK_ASSIGN_STRING_UFMPLUS)
    queryString.append("'")
    queryString.append(" OR (distributionOrder.bestell_typ = '")
    queryString.append(RootAppConstants.ORDER_TYPE_BBXD_STORE_ORDER_STRING_UFMPLUS)
    queryString.append("'")
    queryString.append(" AND distributionArticle.markt_bestell_vorbest_xd_id IS NOT NULL))")

    queryString.append(" AND distributionArticle.status = ?")
    queryString.append(" AND distributionArticle.status_export_store = ?")
    queryString.append(" AND distributionArticle.status_export_mdls = ?")

    if (!includeNullQuantities) {
      queryString.append(" AND NVL(distributionArticle.akt_menge_1, 0) + NVL(distributionArticle.akt_menge_2, 0) + NVL(distributionArticle.akt_menge_3, 0) + NVL(distributionArticle.akt_menge_4, 0) > 0 ");
    }
    queryString.append(" ) ")

    queryString
  } //end of getClauseForPreOrderDistUpdate

  /**Pre Order Update Query */

  def preOrdUpdQry(includeNullQuantities: Boolean) = {
    var params = ""
    if (filterEnty.ordDate != null)
      params.+=(" AND stock.bestell_dat = ? ")
    if (filterEnty.dcNo != 0)
      params.+=(" AND stock.lager_lief_nr = ? ")
    if (filterEnty.deliveryDate != null && !filterEnty.deliveryDate.toString().trim().equals("") && filterEnty.delDateUntil == null)
      params.+=(" AND stock.liefer_dat = ? ")
    else if (filterEnty.deliveryDate != null && !filterEnty.deliveryDate.toString().trim().equals("") && filterEnty.delDateUntil != null && !filterEnty.delDateUntil.toString().trim().equals(""))
      params.+=(" AND stock.liefer_dat BETWEEN TRUNC(?) AND TRUNC(?) ")
    if (!includeNullQuantities) {
      params.+=(" AND stock_art.bestell_menge > 0 ")
    }
    if (filterEnty.mode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE))
      params.+=(" AND stock_art.artikel_status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_PRICE_UPDATED + "'")
    else if (filterEnty.mode.trim().equals(RootAppConstants.UPDATE_MODE_QUANTITY))
      params.+=(" AND stock_art.artikel_status ='" + RootAppConstants.STATUS_PRE_ORDER_ART_QUANTITY_UPDATED + "'")
    // need to change new status for accept both QTY?Price update at time
    else if (filterEnty.mode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE_QUANTITY))
      params.+=(" AND stock_art.artikel_status in ('" + RootAppConstants.STATUS_PRE_ORDER_ART_PRICE_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_QUANTITY_UPDATED + "','" + RootAppConstants.STATUS_PR_QU_UPD + "')")

    """SELECT DISTINCT
         stock_art.vorbest_art_xd_id,
         stock_art.bestell_nr 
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
           AND stock.lief_nr = ?
           
           """.concat(params).concat(
      """ AND eksg.eksg = ?
           AND vl.hier_lfd = ?
           AND stock.bestell_status IN ('""" + RootAppConstants.STATUS_PRE_ORDER_EXPORTED + "')")
  }

  /* create the splittable order(s) based on the number of storeCategories involved in the distribution  */
  def createSplitOrd(con: Connection): ListBuffer[Long] = {
    var resultOrdLb = new ListBuffer[Long]
    var pstmtHead: PreparedStatement = null
    var pstmtzbLief: PreparedStatement = null
    var pstmtset2OrdStatus: PreparedStatement = null
    var pstmt: PreparedStatement = null
    var pstmtSplitAssort: PreparedStatement = null
    var pstmtStGrId: PreparedStatement = null
    var pstmtiSMlandStExists: PreparedStatement = null
    try {

      /*Get the all order which need to be split */
      pstmtSplitAssort = con.prepareStatement(qry4SplitAssort)
      log.debug(" qry4SplitAssort: " + qry4SplitAssort)

      pstmtStGrId = con.prepareStatement(qry4IlandStGrs)
      log.debug(" qry4IlandStGrs: " + qry4IlandStGrs)

      pstmtiSMlandStExists = con.prepareStatement(qry4MlandStExists)
      log.debug(" qry4MlandStExists: " + qry4MlandStExists)

      val lbTidAssort = getSplitAssortments(pstmtSplitAssort)

      lbTidAssort.foreach(tplEle => {
        /*check whether  mland store exists Or not */
        val blnMlandExists = isMlandStExists(tplEle._1, pstmtiSMlandStExists)
        /* Get all the store group id's of the stores involved in distribution */
        val lbStGrId = getIlandStGrs(tplEle._1, pstmtStGrId)

        blnMlandExists match {
          /*If malnd store exists then split the order into splittable orders  based on the number of  
           * store groups involved in the distribution keeping the mland order with mland store distribution  
           * */
          case true => {
            lbStGrId.foreach(stGrEle => {

              /* create split order */
              pstmtHead = con.prepareStatement(query4DistHeaderTab)
              log.debug(" query4DistHeaderTab: " + query4DistHeaderTab)
              val tidOrd = headerIns(tplEle._2, pstmtHead, con)

              /* create split order record in zb_lief_bestellung */
              pstmtzbLief = con.prepareStatement(qry4SplitOrd4zblief)
              log.debug(" qry4SplitOrd4zblief: " + qry4SplitOrd4zblief)
              zbliefbestellungIns(tidOrd._1, tplEle._1, pstmtzbLief, con)

              /* lingk the split order to the island stores in zb_bkz_verteilung */
              pstmt = con.prepareStatement(updSplitOrdRef4IlandStQry)
              log.debug(" updSplitOrdRef4IlandStQry: " + updSplitOrdRef4IlandStQry)
              updSplitOrdRef4IlandSt(tidOrd._1, tplEle._1, stGrEle.intValue, pstmt, con)

              /* update the empty/normal order as MLAND order */
              pstmtset2OrdStatus = con.prepareStatement(query4OrdStatus)
              log.debug(" query4OrdStatus: " + query4OrdStatus)
              set2OrdStatus(tplEle._1, STATUS_MLAND, pstmtset2OrdStatus, con)

              resultOrdLb.append(tidOrd._2)

            }) // end of store group ids              
          }
          /*If malnd store not  exists then split the order into splittable orders  based on the number of  store groups involved in the distribution 
           * Here there is not mland order  
           * */
          case _ => {

            if (lbStGrId.size > 1) lbStGrId.remove(0)
            log.debug(" lbStGrId.size : " + lbStGrId.size)

            lbStGrId.foreach(stGrEle => {

              /* create split order */
              pstmtHead = con.prepareStatement(query4DistHeaderTab)
              log.debug(" query4DistHeaderTab: " + query4DistHeaderTab)
              val tidOrd = headerIns(tplEle._2, pstmtHead, con)

              /* create split order record in zb_lief_bestellung */
              pstmtzbLief = con.prepareStatement(qry4SplitOrd4zblief)
              log.debug(" qry4SplitOrd4zblief: " + qry4SplitOrd4zblief)
              zbliefbestellungIns(tidOrd._1, tplEle._1, pstmtzbLief, con)

              /* lingk the split order to the island stores in zb_bkz_verteilung */
              pstmt = con.prepareStatement(updSplitOrdRef4IlandStQry)
              log.debug(" updSplitOrdRef4IlandStQry: " + updSplitOrdRef4IlandStQry)
              updSplitOrdRef4IlandSt(tidOrd._1, tplEle._1, stGrEle.intValue, pstmt, con)

              /* update the empty/normal order as MLAND order */
              pstmtset2OrdStatus = con.prepareStatement(query4OrdStatus)
              log.debug(" query4OrdStatus: " + query4OrdStatus)
              set2OrdStatus(tplEle._1, STATUS_ILAND, pstmtset2OrdStatus, con)

              resultOrdLb.append(tidOrd._2)

            }) // end of store group ids              
          }
        }
      }) // end of lbTidAssort  
    } catch {
      case sqlE: SQLException => {
        log.error("SCBBXDRUSHGlue() => createSplitOrd () SQL operation is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("SCBBXDRUSHGlue() =>  createSplitOrd() operation is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmtHead != null) pstmtHead.close(); if (pstmtzbLief != null) pstmtzbLief.close()
      if (pstmtset2OrdStatus != null) pstmtset2OrdStatus.close(); if (pstmt != null) pstmt.close();
      if (pstmtSplitAssort != null) pstmtSplitAssort.close()
      if (pstmtiSMlandStExists != null) pstmtiSMlandStExists.close()
      if (pstmtStGrId != null) pstmtStGrId.close()

    }
    resultOrdLb
  } // end of createSplitOrd 

  /* Get all the store group id's of the stores involved in distribution */
  private def getIlandStGrs(tidLief: Long, pstmt: PreparedStatement): ListBuffer[Int] = {
    var rs: ResultSet = null;
    val result: ListBuffer[Int] = ListBuffer()
    try {
      pstmt.setString(1, STATUS_ILAND)
      pstmt.setString(2, RUST_TYP)
      pstmt.setLong(3, tidLief)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        result.append(rs.getInt("ilandGrId"))
      }

    } catch {
      case e: Exception => {
        log.error(" SCBBXDRUSHGlue() getIlandStGrs (): => is failed:" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
    }
    result
  } //getIlandStGrs 

  /* Get all the store group id's of the stores involved in distribution */
  private def isMlandStExists(tidLief: Long, pstmt: PreparedStatement): Boolean = {
    var rs: ResultSet = null;
    var result: Boolean = false
    try {
      pstmt.setString(1, STATUS_ILAND)
      pstmt.setString(2, RUST_TYP)
      pstmt.setLong(3, tidLief)
      rs = pstmt.executeQuery()
      while (rs.next()) result = true
    } catch {
      case e: Exception => {
        log.error(" SCBBXDRUSHGlue() isMainLandStExists (): => is failed:" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
    }
    result
  } //isMainLandStExists 

  /* get the tid  and project id of the splitable order */
  private def getSplitAssortments(pstmt: PreparedStatement): ListBuffer[(Long, Long)] = {
    var rs: ResultSet = null;
    val result: ListBuffer[(Long, Long)] = ListBuffer()
    try {
      pstmt.setString(1, STATUS_NEW)
      pstmt.setString(2, STATUS_NOTIFIED)
      pstmt.setString(3, RUSU_TYP)
      pstmt.setInt(4, filterEnty.supNo.toInt)
      pstmt.setInt(5, filterEnty.dcNo.toInt)
      pstmt.setDate(6, DateUtil.toSqlDate(filterEnty.ordDate)) // distribution order day
      pstmt.setDate(7, DateUtil.toSqlDate(filterEnty.deliveryDate)) // distribution delivery day
      rs = pstmt.executeQuery()

      while (rs.next()) {
        result.append((rs.getLong("tid"), rs.getLong("projId")))
      }

    } catch {
      case e: Exception => {
        log.error(" SCBBXDRUSHGlue() getSplitAssortments (): => is failed:" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
    }
    result
  } //getSplitAssortments 

  private def headerIns(projId: Long, pstmtHead: PreparedStatement, con: Connection): (Long, Long) = {
    var tidOrd = (0l, 0l)
    try {
      val tidLief = getTID(con)
      val ordNbr = genRUSHOrderNumber(con)
      tidOrd = (tidLief, ordNbr)
      pstmtHead.setLong(1, tidLief)
      pstmtHead.setLong(2, ordNbr)
      pstmtHead.setString(3, RUSU_TYP)
      pstmtHead.setDate(4, DateUtil.toSqlDate(filterEnty.ordDate))
      pstmtHead.setDate(5, DateUtil.toSqlDate(filterEnty.deliveryDate))
      pstmtHead.setInt(6, filterEnty.supNo.toInt)
      pstmtHead.setInt(7, filterEnty.dcNo.toInt)
      pstmtHead.setString(8, STATUS_ILAND)
      pstmtHead.setString(9, STATUS_NEW)
      pstmtHead.setString(10, null)
      pstmtHead.setLong(11, projId)
      pstmtHead.setObject(12, null)
      pstmtHead.setObject(13, null)
      pstmtHead.setString(14, FAX_STATUS)
      pstmtHead.setString(15, UFMUtils.trim(filterEnty.userID, 12))
      pstmtHead.setTimestamp(16, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmtHead.setString(17, UFMUtils.trim(filterEnty.userID, 12))
      pstmtHead.setTimestamp(18, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmtHead.execute()
    } catch {
      case e: Exception => {
        tidOrd = (-1l, -1l)
        log.error(" SCBBXDRUSHGlue() headerIns (): =>Data sync operation of Article /store  save/update is failed:" ,e)
        throw e
      }
    }
    tidOrd
  } // end of headerIns

  def getTID(con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(query4TID)
      log.debug(" query4TID =>" + query4TID)
      if (con != null) {
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("tid")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error(" SCBBXDRUSHGlue() => getTID() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("SCBBXDRUSHGlue() => getTID() is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getTID 

  /* Query to get the TID of ZB_BESTELLUNG table*/
  val query4TID = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"
  /**
   * This method creates RUSH order number
   */
  def genRUSHOrderNumber(con: Connection): Long = {
    var orderNr = 0L
    var stmt: Statement = null
    try {
      stmt = con.createStatement()
      val rs = stmt.executeQuery(rushOrderQuery);
      while (rs.next()) {
        orderNr = rs.getLong(1)
      }
      if (orderNr != 0) {
        orderNr = orderNr.+(getOrdAdditionalInfo(con));
        log.info(" Generated Order number " + orderNr)
      }
    } catch {
      case e: Exception => {
        log.error("Could not able create RUSH order from unique sequence")
        val now = new Date();
        val uniqueDate = new SimpleDateFormat("yyyyMMWDDD");
        val uniqueTime = new SimpleDateFormat("HHmmssSSS");
        var orderNr = new BigInteger(uniqueDate.format(now)).add(new BigInteger(uniqueTime.format(now)));
        orderNr.longValue()
      }
    }
    orderNr
  }

  /**
   * This method returns order additional Information.
   */
  def getOrdAdditionalInfo(con: Connection): Long = {
    var addVal = 0L
    var stmt: Statement = null;
    try {
      stmt = con.createStatement()
      val rs = stmt.executeQuery(rushOrdAddtnalInfo)
      while (rs.next()) {
        addVal = rs.getLong(1)
      }
      addVal = addVal.-(1)
    } catch {
      case e: Exception => {
        log.error("Has some technical problem in getting order addtional information")
      }
    }
    addVal

  }

  private def set2OrdStatus(oldTid: Long, status: String, pstmt: PreparedStatement, con: Connection): Unit = {
    try {
      pstmt.setString(1, status)
      pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmt.setString(4, RUSU_TYP)
      pstmt.setLong(5, oldTid)
      pstmt.execute()
    } catch {
      case e: Exception => {
        log.error(" SCBBXDRUSHGlue() set2MLAND (): =>Data sync operation of Article /store  save/update is failed:" ,e)
        throw e
      }
    } finally {
    }
  } // end of set2MLAND

  private def updSplitOrdRef4IlandSt(splitTidLief: Long, oldTidLief: Long, stGrId: Int, pstmt: PreparedStatement, con: Connection): Unit = {
    try {
      pstmt.setLong(1, splitTidLief)
      pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmt.setString(4, RUST_TYP)
      pstmt.setString(5, STATUS_ILAND)
      pstmt.setInt(6, stGrId)
      pstmt.setLong(7, oldTidLief)
      pstmt.execute()
    } catch {
      case e: Exception => {
        log.error(" SCBBXDRUSHGlue() updSplitOrdRef4IlandSt (): => is failed:" ,e)
        throw e
      }
    } finally {
    }
  } // end of updSplitOrdRef4IlandSt

  private def zbliefbestellungIns(splitTidLief: Long, oldTidLief: Long, pstmt: PreparedStatement, con: Connection): Unit = {
    try {
      pstmt.setLong(1, splitTidLief)
      pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmt.setString(4, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date()))

      pstmt.setString(6, RUSU_TYP)
      pstmt.setString(7, RUST_TYP)
      pstmt.setString(8, STATUS_ILAND)
      pstmt.setLong(9, oldTidLief)

      pstmt.execute()
    } catch {
      case e: Exception => {
        log.error(" SCBBXDRUSHGlue() zbliefbestellungIns (): =>Data sync operation of Article /store  save/update is failed:" ,e)
        throw e
      }
    }
  } // end of zbliefbestellungIns   



  val getOrdNumsToUpdRUSHQuery = """
       SELECT DISTINCT 
          bbxd_order_supplier.bestell_nr  as ordNum
          FROM 
          zb_bestellung bbxd_order_store, 
          zb_bestellung bbxd_order_supplier,  
          zb_bkz_verteilung bbxd_store_distribution_art,  
          zb_projekte_xd proj, 
          zb_eksg_xd eksg 
          WHERE 
          bbxd_order_store.tid = bbxd_store_distribution_art.tid 
          AND bbxd_order_supplier.tid(+) = bbxd_store_distribution_art.tid_lief 
          AND bbxd_order_supplier.projekt_xd_id = proj.projekt_xd_id 
          AND proj.eksg_xd_id = eksg.eksg_xd_id 
          AND bbxd_order_store.bestell_dat = TRUNC(?) 
          AND bbxd_order_supplier.lief_nr = ? 
            AND bbxd_order_supplier.bestell_typ = ?
            AND bbxd_order_store.bestell_typ = ?    
    
    """

  def UpdOrdStatusInZB_BestellungQuery(ordnums: String) = """ 
        UPDATE zb_bestellung
          set bestell_status =?, 
          aend_pers_nr     = ? ,
          letz_aend_dat = sysdate
        WHERE bestell_nr IN (""" + ordnums + """)
    """
  val getExpContronId = """
      SELECT t_export_steuerung_xd_id as ecId
             FROM ZB_t_export_steuerung_xd 
             WHERE trunc(liefer_dat) = ?
             AND trunc(bestell_dat)= ?
             AND exp_typ = ?
             AND erste_zweite_lief_kz = ?
             AND vl_hier_lfd = ?
             AND project_xd_id = ?
             AND eksg = ?
             AND lief_nr = ?
             AND lager_lief_nr = ?
    
    """

  val insertExportQuery = """
      insert into ZB_t_export_steuerung_xd 
                        (T_EXPORT_STEUERUNG_XD_ID,
                      bestell_dat,
                      liefer_dat,
                      status,
                      erste_zweite_lief_kz,
                      eksg,
                      exp_typ,
                      lager_lief_nr,
                      lief_nr,
                      project_xd_id,
                      vl_hier_lfd,
                      erst_pers_nr,
                      erst_dat,
                      aend_pers_nr,
                      letz_aend_dat) 
                              values(
                                ? -- ecId
                                ,trunc(?)  -- order date
                                ,?  -- del date
                                ,?  -- status
                                ,?  -- flag
                                ,?  --puar
                                ,?  --exp_type
                                ,?  --dcNo
                                ,?  -- supNo
                                ,?  -- project iD
                                ,?  --slHierLfd
                                ,?  -- created person
                                ,sysdate  -- created date
                                ,?  -- modified person
                                ,sysdate -- last modified date
                                  )
    """



  val updateOMOrderEXPStatusQuery = """
       UPDATE zb_bkz_verteilung 
            SET status_export_store = ? , status_export_mdls = ? 
           WHERE 1=1
           and akt_menge_1 > 0
           and tid_lief IN 
              ( SELECT 
                bkz_distribution.tid_lief 
                FROM 
                zb_bestellung rush_order, 
                zb_bkz_verteilung bkz_distribution,  
                zb_projekte_xd proj, 
                zb_eksg_xd eksg 
                WHERE 
                1=1 
                AND rush_order.bestell_typ = ? 
                AND rush_order.tid = bkz_distribution.tid_lief 
                AND rush_order.projekt_xd_id = proj.projekt_xd_id 
                AND proj.eksg_xd_id = eksg.eksg_xd_id 
                AND rush_order.bestell_dat = TRUNC(?) 
    """
  val updBBXDOrdQry = """UPDATE zb_bkz_verteilung bkz
                           SET status = ? , letz_aend_dat = sysdate 
                                   WHERE tid_lief IN
                           ( 
                           SELECT DISTINCT 
                            bbxd_store_distribution_art.tid_lief
                           FROM
                           zb_bestellung bbxd_order_store,
                           zb_bkz_verteilung bbxd_store_distribution_art,
                           zb_projekte_xd proj,
                           zb_eksg_xd eksg,
                           zb_projekte_vl_xd proj_vl,
                           zb_vl vl
                           WHERE
                           1=1
                           AND bbxd_order_store.tid = bbxd_store_distribution_art.tid_lief
                           AND bbxd_order_store.projekt_xd_id = proj.projekt_xd_id
                           AND proj.eksg_xd_id = eksg.eksg_xd_id
                           AND vl.vl_id = proj_vl.vl_id
                           AND vl.hier_lfd = ?
                           AND eksg.eksg = ? 
                            AND bbxd_order_store.lief_nr = ?"""


    
  val exportControlSeqIdQry = """SELECT HB6_SEQ01.NEXTVAL as ec_Id FROM dual"""
  val getSteeringTableSeqIdQry = """select HB6_SEQ01.nextval from dual"""
  val expOMOrdQry = """{? = call ZB150K01.export_105_preorder(?,?)}"""
  val writeInMsgTbleQry = """{call ZB010K01.log_msg(?,?,?,?)}"""

  def getUpdQry(updMode: String, inCondOrdNumbs: String) = {
    if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE))
      "UPDATE zb_lief_bestellung SET artikel_status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_UPD_EXPORTED + "'  , letz_aend_dat = sysdate " + " WHERE bestell_nr IN (" + inCondOrdNumbs + ")" + " AND  artikel_status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_PRICE_UPDATED + "'"
    else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_QUANTITY))
      "UPDATE zb_lief_bestellung SET artikel_status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_UPD_EXPORTED + "'  , letz_aend_dat = sysdate " + " WHERE bestell_nr IN (" + inCondOrdNumbs + ")" + " AND artikel_status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_QUANTITY_UPDATED + "'"
    // need to change new status for accept both QTY/Price update at time 
    else if (updMode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE_QUANTITY))
      "UPDATE zb_lief_bestellung SET artikel_status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_UPD_EXPORTED + "'  , letz_aend_dat = sysdate " + " WHERE bestell_nr IN (" + inCondOrdNumbs + ")" + " AND artikel_status in( '" + RootAppConstants.STATUS_PRE_ORDER_ART_QUANTITY_UPDATED + "','" + RootAppConstants.STATUS_PRE_ORDER_ART_PRICE_UPDATED + "','" + RootAppConstants.STATUS_PR_QU_UPD + "')"
    else ""
  }

  /* when spilt is allowed the update the order to MLAND order */
  val query4OrdStatus = """
        update zb_bestellung set status      = ?
                  ,aend_pers_nr        = ?
                                   ,letz_aend_dat        = ?          
        where 1=1 
        and status is null
        and bestell_typ = ? 
        and tid         = ?
        
        """

  /*attached ISLAND store(s)  to  the split order according to number of  store groups involved  */
  val updSplitOrdRef4IlandStQry = """
            update  zb_bkz_verteilung zbv set tid_lief = ?
                      ,aend_pers_nr              = ?
                                        ,letz_aend_dat             = ?  
            where 1=1 
            and exists ( select tid  from  
                         zb_bestellung zb
                         ,zb_bkz_grp_xd  a
                         ,zb_bkz_grp_zuord_xd b
                          where 1=1 
                          and a.bkz_grp_xd_id    = b.bkz_grp_xd_id     
                          and zbv.tid            = zb.tid 
                      and b.hier_lfd         = zb.hier_lfd
                          and zb.bestell_typ     = ?
                          and a.bkz_grp_typ      = ?
                      and a.bkz_grp_xd_id    = ?
                        )   
            and      zbv.tid_lief = ?           
          
          """

  /* qry to the all the included   store groups */
  val qry4IlandStGrs = """
  
            select distinct gr.bkz_grp_xd_id as ilandGrId
            from  
             zb_bestellung zb
            ,zb_bkz_verteilung zbv
            ,zb_bkz_grp_xd gr
            ,zb_bkz_grp_zuord_xd grd
            where 1=1 
            and zb.tid             = zbv.tid
            and zb.hier_lfd        = grd.hier_lfd
            and grd.bkz_grp_xd_id  = gr.bkz_grp_xd_id     
            and gr.bkz_grp_typ     = ?
            and zb.bestell_typ     = ?
            and  zbv.tid_lief      = ?   
            """

  val qry4SplitOrd4zblief = """ 
  

            insert into  zb_lief_bestellung 
            
            select 
            distinct 
            ?                         ,
            zlb.BESTELL_NR                     ,
            zlb.BESTELL_TYP                    ,
            zbv.ART_NR                         ,
            zbv.VAR                            ,
            zbv.GEBI_NR                        ,
            zbv.SUBSYS_ART_NR                  ,
            zlb.SOLL_MENGE                     ,
            zlb.BESTELL_MENGE                  ,
            zlb.EK_PREIS_EUR                   ,
            zlb.EK_PREIS_UKZ                   ,
            zlb.EK_PREIS                       ,
            zlb.LIEFER_MENGE                   ,
            ?                              ,
            ?                                  ,
            ?                                  ,
            ?                                  ,
            zlb.VERTEILTE_MENGE                ,
            zlb.ARTIKEL_STATUS                 ,
            zlb.PERS_NR_SPERR                  ,
            zlb.BESTELL_MENGE_LETZT            ,
            zlb.EK_PREIS_EUR_LETZT             ,
            zlb.VORBEST_XD_ID                  ,
            zlb.VORBEST_ART_XD_ID              ,
            zbv.PROJEKTARTIKEL_XD_ID           ,
            zlb.MARKT_BEST_LIEF_XD_ID          ,
            zlb.MARKT_BESTELL_ART_XD_ID        ,
            zlb.MARKT_BEST_LIEF_ART_XD_ID      ,
            zlb.MARKT_BESTELL_ART_LIEF_XD_ID   ,
            zlb.BESTELLUNG_XD_ID               ,
            zlb.WE_MENGE                       ,
            zlb.WE_BOX                         ,
            zlb.MRP                            ,
            zlb.STSTZ                          ,
            zlb.EK_MWST                        ,
            zlb.HSN                            ,
            zlb.CGST                           ,
            zlb.SGST                           ,
            zlb.CESS                           ,
            zlb.IGST                            
  
            from
              zb_lief_bestellung  zlb
             ,zb_bkz_verteilung zbv 
             ,zb_bestellung dist
             ,zb_bestellung rushOrd
             ,zb_bkz_grp_xd  a
             ,zb_bkz_grp_zuord_xd b
            where 1=1
            and rushOrd.tid         = zlb.tid 
            and rushOrd.tid         = zbv.tid_lief 
                        and zlb.art_nr  = zbv.art_nr
                        and zlb.var     = zbv.var
                        and zlb.gebi_nr = zbv.gebi_nr    
            and a.bkz_grp_xd_id     = b.bkz_grp_xd_id  
            and dist.hier_lfd       = b.hier_lfd
            and dist.tid            = zbv.tid 
            and rushOrd.bestell_typ = ?
            and dist.bestell_typ    = ?
                    and a.bkz_grp_typ       = ?
            and zbv.tid_lief        = ?   
  
  """

  val qry4SplitAssort = """
               select tid as tid,zb.projekt_xd_id as projId
                from  
                zb_bestellung zb
                ,zb_projekte_xd proj 
                where 1=1 
                and zb.projekt_xd_id      = proj.projekt_xd_id
                and proj.is_split_allowed != 0 
                and zb.status is null
              and ( zb.bestell_status    = ? OR  zb.bestell_status      = ? )
              and zb.bestell_typ       = ?
              and zb.lief_nr             = ?  
                and zb.lager_lief_nr       = ?
                and trunc(zb.bestell_dat) = trunc(?)
                and trunc(zb.liefer_dat)  = trunc(?)  
  """

  val query4DistHeaderTab = """
                  insert into ZB_BESTELLUNG(
                      TID,                                                               
                      BESTELL_NR,                                                                      
                      BESTELL_TYP,                                                                     
                      BESTELL_DAT ,                                                                    
                      LIEFER_DAT,                                                                      
                      ERSTE_ZWEITE_LIEF_KZ,                                                            
                      LIEF_NR,                                                                         
                      LAGER_LIEF_NR,                                                                   
                      STATUS ,                                                                         
                      BESTELL_STATUS ,                                                                 
                      BESTELL_ART,                                                                     
                      EKSG_XD_ID ,                                                                     
                      PROJEKT_XD_ID,                                                                   
                      PROJEKT_VL_XD_ID  ,                                                              
                      HIER_LFD   ,                                                                     
                      HIER_LFD_VL  ,                                                                   
                      ZEITPUNKT_MARKT_IMPORT,                                                          
                      LIEFER_DAT_NAECHST,                                                              
                      LIEF_DAT_NAECHST_MARKT_ABW ,                                                     
                      FAX_STATUS ,                                                                     
                      KOMMENTAR ,                                                                       
                      ERST_PERS_NR ,                                                                   
                      ERST_DAT   ,                                                                     
                      AEND_PERS_NR ,                                                                   
                      LETZ_AEND_DAT                                                                    
                  ) values(
                   ?          --  TID          1
                    ,?      --  BESTELL_NR   2                                                        
                    ,?     --  BESTELL_TYP        3                                                 
                    ,?             --  BESTELL_DAT 4                                                       
                    ,?             --  LIEFER_DAT   5                                                       
                    ,1           --  ERSTE_ZWEITE_LIEF_KZ                                               
                    ,?          --  LIEF_NR    6                                                     
                    ,?             --  LAGER_LIEF_NR    7                                                  
                    ,?            --  STATUS     8                                                        
                    ,?          --  BESTELL_STATUS  9                                                   
                    ,?          --  BESTELL_ART   10                                                      
                    ,null          --  EKSG_XD_ID                                                         
                    ,?          --  PROJEKT_XD_ID    11                                                     
                    ,?          --  PROJEKT_VL_XD_ID 12                                                       
                    ,?          --  HIER_LFD    (store id)   13                                           
                    ,null       --  HIER_LFD_VL                                                        
                    ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
                    ,null       --  LIEFER_DAT_NAECHST                                                 
                    ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
                    ,?       --  FAX_STATUS           14                                              
                    ,null       --  KOMMENTAR                                                          
                    ,?          --  ERST_PERS_NR  15                                                        
                    ,?          --  ERST_DAT      16                                                       
                    ,?          --  AEND_PERS_NR  17                                                       
                    ,?)         --  LETZ_AEND_DAT 18
                        """

  /*Query to get new RUSH order number */
  val rushOrderQuery = """     SELECT HBJ_SEQ02.nextval FROM dual """
  /* query to get RUSH order additional information */
  val rushOrdAddtnalInfo = """ select c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 ) MD_PLUS from dual """

  val qry4MlandStExists = """
            select 1 as cnt from dual where exists ( 
              select null from   zb_bkz_verteilung zbv 
              where 1=1 
              and not exists ( select 1 from   
                        zb_bestellung zb  
                        ,zb_bkz_grp_xd gr
                        ,zb_bkz_grp_zuord_xd grd                     
                        
                        where 1=1 
                                    and zb.tid             = zbv.tid
                                    and zb.hier_lfd        = grd.hier_lfd   
                                    and grd.bkz_grp_xd_id  = gr.bkz_grp_xd_id     
                                    and  gr.bkz_grp_typ    = ?
                                    and zb.bestell_typ     = ?
                        
                        
                        ) 
            
                and  zbv.tid_lief      = ?
                
                ) 

 
   """

  val qry4GrName = """ 
    select distinct bkz_grp_bez as grName 
                          from  
                           zb_bestellung dist
                          ,zb_bkz_verteilung zbv
                          ,zb_bkz_grp_xd gr
                          ,zb_bkz_grp_zuord_xd grd
                          where 1=1 
                          and dist.tid           = zbv.tid
                          and dist.hier_lfd      = grd.hier_lfd
                          and grd.bkz_grp_xd_id  = gr.bkz_grp_xd_id     
                          and gr.bkz_grp_typ     = '""" + RootAppConstants.STATUS_ILAND + """' 
                          and dist.bestell_typ   in (   '""" + RootAppConstants.RUST_TYP + """' ,  '""" + RootAppConstants.BBST_TYP + """') 
                          and  zbv.tid_lief      in (select tid from zb_bestellung where 1=1 
                                                      and  bestell_typ in ( '""" + RootAppConstants.RUSU_TYP + """','""" + RootAppConstants.BBSU_TYP + """' )  
                                                      and   bestell_nr = ?   
                                                      )
  """

  val qry4IsSplitAssortment = """
          select is_split_allowed   as isSplit from zb_projekte_xd
        where 1=1 
        and projekt_xd_id in ( select projekt_xd_id  from zb_bestellung 
                               where 1=1 
                               and bestell_nr= ?  
                            )
  """

  def updateBBXDStatusQueryNew(subQry: String) = """ 
          UPDATE 
              zb_bestellung SET bestell_status = ?, 
              LETZ_AEND_DAT     = sysdate,
              aend_pers_nr    = ?
              WHERE tid IN (""" + subQry + """)
        """
  val getBBXDOrdNumQueryNew = """
     select distinct dist.tid as ordNum 
        FROM zb_bestellung dist,
         zb_bkz_verteilung zbkz,
         zb_projekte_vl_xd prosl,
         ZB_VL sl
      WHERE dist.tid=zbkz.tid_lief
        and dist.projekt_xd_id=prosl.projekt_xd_id
        and prosl.vl_id=sl.vl_id
        and dist.liefer_dat=trunc(?) 
        and dist.erste_zweite_lief_kz=? 
        and dist.lief_nr=? 
        and dist.PROJEKT_XD_ID=?
        and sl.hier_lfd=? 
        and dist.bestell_dat=trunc(?) 
        and dist.bestell_typ= ? 
    """
  /** Get The BBXD OrderNumInConditionQuery of SCBBXDRUSHGlue*/

  def getBBXDOrdNumInConditionQueryNew(oldStatus: String, newStatus: String, includeNullQuantities: Boolean) = {
    val updateQuery = new StringBuffer()
    if (oldStatus != null && oldStatus.trim.equals(RootAppConstants.STATUS_ORDER_NEW) && newStatus != null &&
      (newStatus.trim.equals(RootAppConstants.STATUS_ORDER_ORDERED) || newStatus.trim.equals(RootAppConstants.STATUS_ORDER_NOTIFIED))) {
      updateQuery.append(" AND dist.bestell_status IN ('" + RootAppConstants.STATUS_ORDER_NEW + "','" + RootAppConstants.STATUS_ORDER_NOTIFIED + "')")
    } else {
      updateQuery.append(" AND dist.bestell_status IN ('" + oldStatus.trim + "')")
    }

    if (!includeNullQuantities) {
      updateQuery.append(" and nvl(zbkz.akt_menge_1, 0)+nvl(zbkz.akt_menge_2, 0)+nvl(zbkz.akt_menge_3, 0)+nvl(zbkz.akt_menge_4, 0)>0")
    }
    updateQuery
  }

  def updateBBXDStatusQuery(subQry: String) = """ 
          UPDATE 
              zb_bestellung SET bestell_status = ?, 
              LETZ_AEND_DAT     = sysdate,
              aend_pers_nr    = ?
              WHERE tid IN (""" + subQry + """)
        """
              
   val updateOrderQuery = """ 
          UPDATE 
              zb_bestellung SET bestell_status = ?, 
              FAX_STATUS = ?, 
              BESTELL_ART = ?,
              LETZ_AEND_DAT     = sysdate,
              aend_pers_nr    = ?
              WHERE tid =?
        """
   
   val updateNotifyQuery = """ 
          UPDATE 
              zb_bestellung SET bestell_status = ?,              
              LETZ_AEND_DAT     = sysdate,
              aend_pers_nr    = ?
              WHERE tid =?
        """
  val updateBBXDEPRStatusQuery = """ select distinct zbkz.tid 
                            FROM zb_bestellung dist,
                                 zb_bkz_verteilung zbkz,
                                 zb_projekte_vl_xd prosl,
                                 ZB_VL sl
                           WHERE dist.tid  = zbkz.tid_lief
                                AND dist.projekt_xd_id=prosl.projekt_xd_id
                                AND prosl.vl_id=sl.vl_id
                              AND dist.bestell_dat = TRUNC(?)
                                AND dist.liefer_dat = TRUNC(?)
                              AND dist.erste_zweite_lief_kz=?
                              AND sl.hier_lfd=?
                              AND dist.PROJEKT_XD_ID = ?
                                AND dist.bestell_typ = ? 
                              
  """

  val getBBXDEXPOrdNumQuery = """ select distinct dist.tid as ordNum 
                        FROM zb_bestellung dist,
                             zb_bkz_verteilung zbkz,
                             zb_projekte_vl_xd prosl,
                             ZB_VL sl
                        WHERE dist.tid=zbkz.tid_lief
                            and dist.projekt_xd_id=prosl.projekt_xd_id
                            and prosl.vl_id=sl.vl_id
                            and sl.hier_lfd=?
                            AND dist.bestell_dat = TRUNC(?)
                            AND dist.liefer_dat = TRUNC(?)
                          AND dist.PROJEKT_XD_ID = ?
                          and dist.erste_zweite_lief_kz = ? 
    
    
    """

  val updateStockDisbQry = """ UPDATE zb_bkz_verteilung
                      SET status_export_store            = ? ,
                        status_export_mdls               = ? ,
                        letz_aend_dat                    = sysdate
                  WHERE tid = ?
                    and   tid_lief = ?
                    and akt_menge_1 > 0 """

 val getStockDisbQry1 = """  SELECT DISTINCT distributionarticle.tid AS tid ,
  distributionarticle.tid_lief          AS tid_lief
FROM zb_bestellung distributionOrder,
  zb_bkz_verteilung distributionArticle,
  zb_bestellung stockOrder,
  zb_lief_bestellung stockArticle
WHERE distributionOrder.tid                 = distributionArticle.tid
AND stockOrder.tid                          = stockArticle.tid
AND stockArticle.tid                        = distributionArticle.tid_lief
AND stockOrder.bestell_typ                  = ?
AND distributionOrder.projekt_xd_id                   = ?
AND distributionOrder.bestell_dat           = TRUNC(?)
AND distributionOrder.liefer_dat            = TRUNC(?)
AND distributionOrder.erste_zweite_lief_kz  = ?
AND (distributionOrder.bestell_typ          = ?
OR distributionOrder.bestell_typ            = ?
OR distributionOrder.bestell_typ            = ? )
AND distributionArticle.status_export_store = ?
AND distributionArticle.status_export_mdls  = ? """


  val getStockDisbQry = """ SELECT DISTINCT distributionarticle.tid as tid ,
                           distributionarticle.tid_lief as tid_lief
                    FROM zb_bestellung distributionOrder,
                      zb_bkz_verteilung distributionArticle,
                      zb_bestellung stockOrder,
                      zb_lief_bestellung stockArticle,
                      zb_projektartikel_xd projectArticle,
                      zb_projekte_xd project,
                      zb_projekte_vl_xd proj_vl,
                      zb_vl vl
                    WHERE distributionOrder.tid                          = distributionArticle.tid
                    AND stockOrder.tid                                   = stockArticle.tid
                    AND stockArticle.tid                                 = distributionArticle.tid_lief
                    AND stockArticle.projektartikel_xd_id                = distributionArticle.projektartikel_xd_id
                    AND projectArticle.projektartikel_xd_id              = distributionArticle.projektartikel_xd_id
                    AND project.projekt_xd_id                            = projectArticle.projekt_xd_id
                    AND project.projekt_xd_id                            = proj_vl.projekt_xd_id
                    AND stockOrder.projekt_vl_xd_id                      = proj_vl.projekt_vl_xd_id
                    AND vl.vl_id                                         = proj_vl.vl_id
                      AND stockOrder.bestell_typ                           = ?
                    AND vl.hier_lfd                                      = ?
                    AND project.projekt_xd_id                            = ?
                    AND distributionOrder.bestell_dat                    = TRUNC(?)
                    AND distributionOrder.liefer_dat                     = TRUNC(?)
                    AND distributionOrder.erste_zweite_lief_kz           = ?
                    AND (distributionOrder.bestell_typ                   = ?
                    OR distributionOrder.bestell_typ                     = ?
                    OR distributionOrder.bestell_typ                    = ?  )
                    AND distributionArticle.status_export_store          = ?
                    AND distributionArticle.status_export_mdls           = ? """
  
  val getExpControlId = """
		  SELECT t_export_steuerung_xd_id as ecId, status
						 FROM ZB_t_export_steuerung_xd 
						 WHERE liefer_dat = ?
						 AND bestell_dat= ?
						 AND exp_typ = ?
						 AND erste_zweite_lief_kz = ?
						 AND vl_hier_lfd = ?
						 AND project_xd_id = ? 
             AND exp_nr  """ +
    (filterEnty.selStGroupId.nonEmpty match {
      case true => "= " + filterEnty.selStGroupId.toInt
      case _    => "is null"
    })
  val updateExpControlId = """
             Update ZB_t_export_steuerung_xd 
             set status = ?
             WHERE liefer_dat = ?
             AND bestell_dat= ?
             AND exp_typ = ?
             AND erste_zweite_lief_kz = ?
             AND vl_hier_lfd = ?
             AND project_xd_id = ? 
             and status = 0
                         AND exp_nr """+
                        ( filterEnty.selStGroupId.nonEmpty match {
        case true =>  "= "+filterEnty.selStGroupId.toInt
        case _ =>  "is null"
      })
      
      val deleteExpControlId = """
      delete  ZB_t_export_steuerung_xd 
             WHERE liefer_dat = ?
             AND bestell_dat= ?
             AND erste_zweite_lief_kz = ?
             AND vl_hier_lfd = ?
             AND project_xd_id = ? 
             AND exp_typ in (1, 4)
             and status = 0
             
                         AND exp_nr  """+
                        ( filterEnty.selStGroupId.nonEmpty match {
        case true =>  "= "+filterEnty.selStGroupId.toInt
        case _ =>  "is null"
      })
  
  val insertExportSterungQuery = """
      insert into ZB_t_export_steuerung_xd 
                        (T_EXPORT_STEUERUNG_XD_ID,
                      bestell_dat,
                      liefer_dat,
                      status,
                      erste_zweite_lief_kz,
                      exp_typ,
                      project_xd_id,
                      vl_hier_lfd,
                      erst_pers_nr,
                      erst_dat,
                      aend_pers_nr,
                      letz_aend_dat,
                                            exp_nr) 
                              values(
                                 ?  -- ecId
                                ,trunc(?)  -- order date
                                ,?  -- del date
                                ,?  -- status
                                ,?  -- flag
                                ,?  --exp_type
                                ,?  -- project iD
                                ,?  --slHierLfd
                                ,?  -- created person
                                ,sysdate  -- created date
                                ,?  -- modified person
                                ,sysdate -- last modified date
                                ,?  )
                  """
  val isMDLSExpAllow4PuarQry = """ select hold_mdls_exp as ExpAllow from zb_eksg_xd where eksg = ? """

  val updStatus4WS = """
    update zb_bkz_verteilung set bestellung_xd_id=1
       where tid_lief = (SELECT tid FROM zb_bestellung where bestell_nr = ?)
       and status is not null and status !='EXP'
       and nvl(bestellung_xd_id,0)!=2
    """
  val upStatus4WSPreOrd = """
    update zb_lief_bestellung set  bestellung_xd_id=1
       where bestell_nr =?
       and nvl(artikel_status,'NEW') in ( 'ADD', 'UPD', 'PR_UPD', 'QU_UPD', 'PRE_DEL','PR_QU_UPD')
       and nvl(bestellung_xd_id,0)!=2
    """
  val updateHeadStatus = """
    update zb_bestellung set bestellung_xd_id=1  where bestell_nr =?
    """
  
  val updateOrdStatus = """
    update zb_bestellung
    								set bestell_status=?,
    								bestell_dat= ?,
    								aend_pers_nr= ? , 
    								letz_aend_dat= sysdate 
    								where bestell_nr = ?
    """
   val updateArtStatusQry = """
    update zb_lief_bestellung 
    									set artikel_status=?, 
    									aend_pers_nr = ?, 
    									letz_aend_dat= sysdate 
    							where  projektartikel_xd_id = ? 
    							and bestell_nr = ? 
    							and (artikel_status IS NULL or artikel_status in ('NOTIFY','NOTIFY_ADD','NOTIFY_DEL'))
    """
   
 
   
  
}