package net.metrosystems.ufm.common.reports.entity

import java.sql.{ SQLException, PreparedStatement, ResultSet, Connection, CallableStatement }
import java.util.{ Date, TimeZone }
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants
import scala.collection.mutable.ListBuffer
import scala.collection.JavaConversions._
import scala.util.control.Breaks._
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.math.BigDecimal 
 import net.metrosystems.base.web.RootAppConstants.RUST_TYP
import net.metrosystems.base.web.RootAppConstants.RUSU_TYP
import net.metrosystems.base.web.RootAppConstants.STATUS_ILAND
import net.metrosystems.base.web.RootAppConstants.STATUS_MLAND
import net.metrosystems.base.web.RootAppConstants.MLAND_TYP_UI
import net.metrosystems.base.web.RootAppConstants.ISLAND_TYP_UI
import net.metrosystems.base.web.RootAppConstants.BBSU_TYP

/**
 * Glue for common Reports class
 */
@serializable
class ReportsGlue(var rptsEnty: ReportsEntity) extends DBGlue[ReportsRsltEntity] {

  def defaultMapping = (rs: ResultSet) => ReportsRsltEntity(rs.getInt("art_nr"),
    rs.getInt("var"),
    rs.getInt("gebi_nr"),
    rs.getString("art_bez"),
    rs.getString("variant_text"),
    rs.getString("gebi"),
    rs.getInt("subsys_art_nr"))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: ReportsRsltEntity) = {}
  def update(entity: ReportsRsltEntity) = {}
  def loadAll = _load("", Nil)

  /**Get The Report Data from ReportsEntity*/
  def getReportData(rDesc: ReportDescription): ListBuffer[ReportsRsltEntity] = {
    val rptsRsltEntyLst = ListBuffer.empty[ReportsRsltEntity]
    rDesc.status_=(RootAppConstants.STATUS_RUNNING)
    val curReportEntity = rDesc.props.get("ReportEntity").get.asInstanceOf[ReportsEntity]
    /**set the updated report entity in Global level*/
    this.rptsEnty = curReportEntity
    val rptType = rptsEnty.rType
    val con = RootApp.datasource.getConnection()
    con.setAutoCommit(false)
    try {
      var meldung = "Start getting report data for report type :" + rptType
      log.info(meldung)
      writeInMsgTable(con, "ZB_REPORTS_XD", meldung, RootAppConstants.PRIORITY_INFO, null)
      rptsRsltEntyLst.++=(rptType match {
        case RootAppConstants.DEVIATION_LIST => getDevListData(con)
        case RootAppConstants.PAXD_ORDER => getPaxdData(con, preRptGenProcess(con))
        case RootAppConstants.SOQ => getSoqData(con, preRptGenProcess(con))
        case _ => log.error("Invalid Report type"); null
      })
      /**Online article description demand*/
      if (rptsRsltEntyLst != null && !rptsRsltEntyLst.isEmpty) setMDArticleAddleInfo4Reports(rptsRsltEntyLst, con)
      meldung = "Finished getting report data for report type :" + rptType + ": article size : " + rptsRsltEntyLst.size()
      writeInMsgTable(con, "ZB_REPORTS_XD", meldung, RootAppConstants.PRIORITY_INFO, null)
      log.info(meldung)
      if(!con.getAutoCommit()) con.commit()
    } catch {
      case e: Exception =>
        log.error("Exception occured while fetching excel report data in getReportData method")
        throw e
    } finally {
      if (con != null) con.close
    }
    //QC24357 - the user will received the DATA FETCHED message instead of FINISHED
    rDesc.status_=(RootAppConstants.STATUS_REPORT_DATA_FETCHED)
    var v=rptsRsltEntyLst.filter( { x => x.buyingPriceUFM==null })
    v.foreach { x => x.buyingPriceUFM=BigDecimal.ZERO }
    rptsRsltEntyLst
  }

  /**Get Deviation ListData from ReportsRsltEntity*/
  def getDevListData(con: Connection): ListBuffer[ReportsRsltEntity] = {

    var devlistQuery: PreparedStatement = null
    var rs: ResultSet = null
    val rptsRsltEntyLst = ListBuffer[ReportsRsltEntity]()

    try {
      devlistQuery = con.prepareStatement(getDevListQuery)
      log.debug("getDeviation List Query :" + getDevListQuery)
      var index = 1
      if (rptsEnty.assrt != null && !rptsEnty.assrt.trim().equals("")) {
        devlistQuery.setLong(index, getProjectId(con))
        index += 1
      }
      if (rptsEnty.puar != 0) {
        devlistQuery.setInt(index, rptsEnty.puar)
        index += 1
      }
      if (rptsEnty.artNos != null && !rptsEnty.artNos.trim().equals("")) {
        devlistQuery.setString(index, ',' + rptsEnty.artNos + ',')
        index += 1
      }
//      IM22199798 display data of sub sl also
//      if (rptsEnty.sl != 0) {
//        devlistQuery.setInt(index, RootApp.vl_HierLfd)
//        index += 1
//      }
      if (rptsEnty.stores != null && !rptsEnty.stores.trim().equals("")) {
        devlistQuery.setString(index, ',' + rptsEnty.stores + ',')
        index += 1
      }
      if ((rptsEnty.ordDayFrm != null && !rptsEnty.ordDayFrm.toString().trim().equals("")) || (rptsEnty.ordDayTill != null && !rptsEnty.ordDayTill.toString().trim().equals(""))) {
        devlistQuery.setDate(index, new java.sql.Date(if (rptsEnty.ordDayFrm == null) rptsEnty.ordDayTill.getTime() else rptsEnty.ordDayFrm.getTime()))
        index += 1
        devlistQuery.setDate(index, new java.sql.Date(if (rptsEnty.ordDayTill == null) rptsEnty.ordDayFrm.getTime() else rptsEnty.ordDayTill.getTime()))
        index += 1
      }
      if ((rptsEnty.delDayFrm != null && !rptsEnty.delDayFrm.toString().trim().equals("")) || (rptsEnty.delDayTill != null && !rptsEnty.delDayTill.toString().trim().equals(""))) {
        devlistQuery.setDate(index, new java.sql.Date(if (rptsEnty.delDayFrm == null) rptsEnty.delDayTill.getTime() else rptsEnty.delDayFrm.getTime()))
        index += 1
        devlistQuery.setDate(index, new java.sql.Date(if (rptsEnty.delDayTill == null) rptsEnty.delDayFrm.getTime() else rptsEnty.delDayTill.getTime()))
        index += 1
      }
      if (rptsEnty.artNos != null && !rptsEnty.artNos.trim().equals("")) {
        devlistQuery.setString(index, ',' + rptsEnty.artNos + ',')
        index += 1
      }
       if (rptsEnty.dcNo != 0){
        devlistQuery.setInt(index, rptsEnty.dcNo)
        index += 1
       }
      if ((rptsEnty.ordDayFrm != null && !rptsEnty.ordDayFrm.toString().trim().equals("")) || (rptsEnty.ordDayTill != null && !rptsEnty.ordDayTill.toString().trim().equals(""))) {
        devlistQuery.setDate(index, new java.sql.Date(if (rptsEnty.ordDayFrm == null) rptsEnty.ordDayTill.getTime() else rptsEnty.ordDayFrm.getTime()))
        index += 1
        devlistQuery.setDate(index, new java.sql.Date(if (rptsEnty.ordDayTill == null) rptsEnty.ordDayFrm.getTime() else rptsEnty.ordDayTill.getTime()))
        index += 1
      }
      if ((rptsEnty.delDayFrm != null && !rptsEnty.delDayFrm.toString().trim().equals("")) || (rptsEnty.delDayTill != null && !rptsEnty.delDayTill.toString().trim().equals(""))) {
        devlistQuery.setDate(index, new java.sql.Date(if (rptsEnty.delDayFrm == null) rptsEnty.delDayTill.getTime() else rptsEnty.delDayFrm.getTime()))
        index += 1
        devlistQuery.setDate(index, new java.sql.Date(if (rptsEnty.delDayTill == null) rptsEnty.delDayFrm.getTime() else rptsEnty.delDayTill.getTime()))
        index += 1
      }
      if (rptsEnty.artNos != null && !rptsEnty.artNos.trim().equals("")){
        devlistQuery.setString(index, ',' + rptsEnty.artNos + ',')
        index += 1
      }
      if (rptsEnty.dcNo != 0){
        devlistQuery.setInt(index, rptsEnty.dcNo)
        index += 1
       }

      rs = devlistQuery.executeQuery()

      var tmpArticleNumber: Integer = null
      var tmpVariantNumber: Integer = null
      var tmpBundleNumber: Integer = null
      var tmpOrderDate: Date = null
      var tmpDeliveryDate: Date = null
      var tmpStoreNumber: Integer = null
      var tmpDCNumber: Integer = null

      var artOrdDelInfo: ReportsRsltEntity = null
      var store: ReportsStoreEntity = null

      var added = false
      val allStores = getAllStores()
      while (rs.next()) {
        val orderDate = new Date(rs.getDate(1).getTime())
        val deliveryDate = new Date(rs.getDate(2).getTime())
        val articleNumber = new Integer(rs.getInt(3))
        val variantNumber = new Integer(rs.getInt(4))
        val bundleNumber = new Integer(rs.getInt(5))
        val articleDescription = rs.getString(6)
        val variantDescription = rs.getString(7)
        val bundleDescription = rs.getInt(8)
        val packType = rs.getString(9)
        val subsysArticleNumber = new Integer(rs.getInt(10))
        val storeNumber = new Integer(rs.getInt(11))
        val quantityToBeStore =rs.getBigDecimal(12)
        val quantityAsIsStore = rs.getBigDecimal(13)
        val dcNumber = new Integer(rs.getInt(14))

        if ((tmpArticleNumber == null || tmpArticleNumber.compareTo(articleNumber) != 0)
          || (tmpVariantNumber == null || tmpVariantNumber.compareTo(variantNumber) != 0)
          || (tmpBundleNumber == null || tmpBundleNumber.compareTo(bundleNumber) != 0)
          || (tmpOrderDate == null || tmpOrderDate.compareTo(orderDate) != 0)
          || (tmpDeliveryDate == null || tmpDeliveryDate.compareTo(deliveryDate) != 0)
          || (tmpDCNumber == null || tmpDCNumber.compareTo(dcNumber) != 0)) {
          // if new article reset all temp flags
          tmpArticleNumber = articleNumber
          tmpVariantNumber = variantNumber
          tmpBundleNumber = bundleNumber
          tmpOrderDate = orderDate
          tmpDeliveryDate = deliveryDate
          tmpStoreNumber = null
          tmpDCNumber = dcNumber

          // save previous article before starting new one
          if (artOrdDelInfo != null) {
            groupArticleData(rptsRsltEntyLst, artOrdDelInfo, allStores)
            added = true
          }

          artOrdDelInfo = ReportsRsltEntity(articleNumber, variantNumber, bundleNumber,
            articleDescription, variantDescription, bundleDescription.toString() + " " + packType,
            subsysArticleNumber)
          artOrdDelInfo.setOrderDate(orderDate)
          artOrdDelInfo.setDeliveryDate(deliveryDate)
          artOrdDelInfo.setPackType(packType)
          artOrdDelInfo.setDcNumber(dcNumber) 

          added = false
        }

        if (tmpStoreNumber == null || tmpStoreNumber.compareTo(storeNumber) != 0) {
          // new article or new store for current article
          tmpStoreNumber = storeNumber
          store = new ReportsStoreEntity(storeNumber, "", quantityToBeStore, quantityAsIsStore)
          if (artOrdDelInfo != null && artOrdDelInfo._getStoreData().size < 118) //limitation of 256 columns in excel, so max. 118 stores are possible (don't forget the other static columns)
            artOrdDelInfo.addStoreData(store)
        } else if (tmpStoreNumber != null && tmpStoreNumber.compareTo(storeNumber) == 0) {
          // additionalrecord for current store and current article
          // because we may get multiple records for different orders
          if(quantityToBeStore.intValue()>0) store.setToBeStore(quantityToBeStore)
          store.setAsIsStore(store.getAsIsStore().add(quantityAsIsStore))
        }

        // sum up the store quantities on SL level
        if (artOrdDelInfo != null) {
          artOrdDelInfo.setToBeSl(artOrdDelInfo.getToBeSl().add(quantityToBeStore))
          artOrdDelInfo.setAsIsSl(artOrdDelInfo.getAsIsSl().add(quantityAsIsStore))
        }

      }
      // add last article
      if (artOrdDelInfo != null && !added) {
        groupArticleData(rptsRsltEntyLst, artOrdDelInfo, allStores)
        added = true
      }
    } catch {
      case e: Exception => log.error("Exception occured while fetching excel report data:\n" ,e)
    } finally {
      if (devlistQuery != null) devlistQuery.close
      if (rs != null) rs.close
    }
    rptsRsltEntyLst

  }

  def groupArticleData(rptsRsltEntyLst: ListBuffer[ReportsRsltEntity], artOrdDelInfo: ReportsRsltEntity, allStores: ListBuffer[Int]) = {
    var sumToBeSL = new BigDecimal(0)
    var sumAsIsSL = new BigDecimal(0)
    var dataPresent = false

    // logic to add missing stores
    val stores = artOrdDelInfo._getStoreData()
    val newStores = ListBuffer[ReportsStoreEntity]()

    val storeItr = stores.iterator
    var curStore: ReportsStoreEntity = null

    curStore = storeItr.next()
    var idx = 0
    for (idx <- 0 to (allStores.size - 1)) {
      //QC19850 : excel limitation of 256 columns means max 118 stores are allowd in report.
      breakable {
        if(newStores.size >= 118) break
        //limitation of 256 columns in excel, so max. 118 stores are possible (don't forget the other static columns)
      
        if (allStores.toList.get(idx) == curStore.getStoreNumber()) {
          newStores.+=(curStore)
          if (storeItr.hasNext())
            curStore = storeItr.next()
        } else {
          var dummyStore = new ReportsStoreEntity(allStores.toList.get(idx), "", null, null)
          newStores.+=(dummyStore)
        }
      }
    }

    artOrdDelInfo._setStoreData(newStores)

    artOrdDelInfo._getStoreData().foreach(store => {
      if (store.getToBeStore != null || store.getAsIsStore() != null)
        dataPresent = true
      sumToBeSL = if (store.getToBeStore != null) sumToBeSL.add(store.getToBeStore) else sumToBeSL
      sumAsIsSL = if (store.getAsIsStore != null) sumAsIsSL.add(store.getAsIsStore) else sumAsIsSL
    })

    /**    if all values are null this article should not be present on report*/

    if (dataPresent) {
      artOrdDelInfo.setToBeSl(sumToBeSL)
      artOrdDelInfo.setAsIsSl(sumAsIsSL)
      rptsRsltEntyLst.+=(artOrdDelInfo)
    }
  }

  /**Get PAXD Data from ReportsRsltEntity*/
  def getPaxdData(con: Connection, rptNumb: Int): ListBuffer[ReportsRsltEntity] = {

    var paxdQuery: PreparedStatement = null
    var rs: ResultSet = null
    val rptsRsltEntyLst = ListBuffer[ReportsRsltEntity]()

    try {
      paxdQuery = con.prepareStatement(getPaxdQuery)
      log.debug("get Paxd Query :" + getPaxdQuery)
      paxdQuery.setInt(1, rptNumb)

      rs = paxdQuery.executeQuery()

      var tmpArticleNumber: Integer = null
      var tmpVariantNumber: Integer = null
      var tmpBundleNumber: Integer = null
      var tmpSupplierNumber: Integer = null
      var tmpDeliveryDate: Date = null

      var artOrdDelInfo: ReportsRsltEntity = null
      var store: ReportsStoreEntity = null

      var added = false
      while (rs.next()) {
        val supplierNumber = new Integer(rs.getInt(1))
        val orderNumber = rs.getBigDecimal(2)
        val deliveryDate = new Date(rs.getDate(3).getTime())
        val articleNumber = new Integer(rs.getInt(4))
        val variantNumber = new Integer(rs.getInt(5))
        val bundleNumber = new Integer(rs.getInt(6))
        val articleDescription = rs.getString(7)
        val variantDescription = rs.getString(8)
        val bundleDescription = new Integer(rs.getInt(9))
        val packType = rs.getString(10)
        val subsysArticleNumber = new Integer(rs.getInt(11))
        val eanNumber = rs.getBigDecimal(12)
        val storeNumber = new Integer(rs.getInt(13))
        val quantityAsIs = rs.getBigDecimal(14)
        val sumAsIs = rs.getBigDecimal(15)
        val buyingPrice = rs.getBigDecimal(16) //new Integer(rs.getInt(16))

        if ((tmpArticleNumber == null || tmpArticleNumber.compareTo(articleNumber) != 0)
          || (tmpVariantNumber == null || tmpVariantNumber.compareTo(variantNumber) != 0)
          || (tmpBundleNumber == null || tmpBundleNumber.compareTo(bundleNumber) != 0)
          || (tmpSupplierNumber == null || tmpSupplierNumber.compareTo(supplierNumber) != 0)
          || (tmpDeliveryDate == null || tmpDeliveryDate.compareTo(deliveryDate) != 0)) {

          tmpArticleNumber = articleNumber
          tmpVariantNumber = variantNumber
          tmpBundleNumber = bundleNumber
          tmpSupplierNumber = supplierNumber
          tmpDeliveryDate = deliveryDate

          if (artOrdDelInfo != null) {
            rptsRsltEntyLst.+=(artOrdDelInfo);
            added = true;
          }

          artOrdDelInfo = ReportsRsltEntity(articleNumber, variantNumber, bundleNumber,
            articleDescription, variantDescription, bundleDescription.toString() + " " + packType, subsysArticleNumber)
          artOrdDelInfo.setDeliveryDate(deliveryDate)
          artOrdDelInfo.setSupplierNumber(supplierNumber)
          if (orderNumber != null) artOrdDelInfo.setOrderNumber(orderNumber)
          if (eanNumber != null) artOrdDelInfo.setBuyingEAN(eanNumber)
          artOrdDelInfo.setSumAsIs(sumAsIs)
          if (buyingPrice != null) artOrdDelInfo.setBuyingPriceMMS(buyingPrice)
          artOrdDelInfo.setPackType(packType)

          store = new ReportsStoreEntity(storeNumber, "", null, quantityAsIs)
          artOrdDelInfo.addStoreData(store);

          added = false;
        } else {
          store = new ReportsStoreEntity(storeNumber, "", null, quantityAsIs)
          if (artOrdDelInfo != null) artOrdDelInfo.addStoreData(store)
        }
      }
      if (artOrdDelInfo != null && !added) {
        rptsRsltEntyLst.+=(artOrdDelInfo)
        added = true
      }
    } catch {
      case e: Exception => log.error("Error in getPaxdData call",e)
    } finally {
      if (paxdQuery != null) paxdQuery.close()
      if (rs != null) rs.close()
    }
    rptsRsltEntyLst
  }

  /**Get The StockOrder Data from ReportsRsltEntity*/
  def getSoqData(con: Connection, rptNumb: Int): ListBuffer[ReportsRsltEntity] = {
    var soqQuery: PreparedStatement = null
    var rs: ResultSet = null
    val rptsRsltEntyLst = ListBuffer[ReportsRsltEntity]()

    try {
      soqQuery = con.prepareStatement(getSoqQuery)
      log.debug("get Soq Query :" + getSoqQuery)
      soqQuery.setInt(1, rptNumb)

      rs = soqQuery.executeQuery()

      var tmpArticleNumber: Integer = null
      var tmpVariantNumber: Integer = null
      var tmpBundleNumber: Integer = null
      var tmpOrderNumber: BigDecimal = null
      var tmpOrderType: String = null
      var tmpOrderDate: Date = null
      var tmpDeliveryDate: Date = null
      var tmpDCNumber: Integer = null

      var artOrdDelInfo: ReportsRsltEntity = null
      var store: ReportsStoreEntity = null

      var added = false
      while (rs.next()) {
        val repoNumber = new Integer(rs.getInt(1))
        val repoMasterId = new Integer(rs.getInt(2))
        val articleNumber = new Integer(rs.getInt(3))
        val variantNumber = new Integer(rs.getInt(4))
        val bundleNumber = new Integer(rs.getInt(5))
        val articleDescription = rs.getString(6)
        val variantDescription = rs.getString(7)
        val bundleDescription = new Integer(rs.getInt(8))
        val packType = rs.getString(9)
        val subsysArticleNumber = new Integer(rs.getInt(10))
        val eanNumber = rs.getBigDecimal(11)
        val supplierNumber = new Integer(rs.getInt(12))
        val supplierName = rs.getString(13)
        val storeNumber = new Integer(rs.getInt(14))
        val quantityAsIs = rs.getBigDecimal(15)
        val sumAsIs = rs.getBigDecimal(16)
        val buyingPriceMMS = rs.getBigDecimal(17) //new Integer(rs.getInt(17))
        val orderType = rs.getString(18)
        val orderNumber = rs.getBigDecimal(19)
        val orderDate = rs.getDate(20)
        val deliveryDate = rs.getDate(21)
        val totalBoxes = new Integer(rs.getInt(22))
        val buyingPriceUFM = rs.getBigDecimal(23) //new Integer(rs.getInt(23))
        val moq = rs.getBigDecimal(24) //new Integer(rs.getInt(24))
        val orderFactor = rs.getBigDecimal(25) //new Integer(rs.getInt(25))
        val dcNumber = new Integer(rs.getInt(26))

        if ((tmpArticleNumber == null || tmpArticleNumber.compareTo(articleNumber) != 0)
          || (tmpVariantNumber == null || tmpVariantNumber.compareTo(variantNumber) != 0)
          || (tmpBundleNumber == null || tmpBundleNumber.compareTo(bundleNumber) != 0)
          || (tmpOrderNumber == null || tmpOrderNumber.compareTo(orderNumber) != 0)
          || (tmpOrderType == null || tmpOrderType.compareTo(orderType) != 0)
          || (tmpOrderDate == null || tmpOrderDate.compareTo(orderDate) != 0)
          || (tmpDeliveryDate == null || tmpDeliveryDate.compareTo(deliveryDate) != 0)
          || (tmpDCNumber == null || tmpDCNumber.compareTo(dcNumber) != 0)) {

          tmpArticleNumber = articleNumber
          tmpVariantNumber = variantNumber
          tmpBundleNumber = bundleNumber
          tmpOrderNumber = orderNumber
          tmpOrderType = orderType
          tmpOrderDate = orderDate
          tmpDeliveryDate = deliveryDate
          tmpDCNumber = dcNumber

          if (artOrdDelInfo != null) {
            rptsRsltEntyLst.+=(artOrdDelInfo)
            added = true
          }

          artOrdDelInfo = ReportsRsltEntity(articleNumber, variantNumber, bundleNumber,
            articleDescription, variantDescription, bundleDescription.toString() + " " + packType, subsysArticleNumber)
          artOrdDelInfo.setBuyingEAN(eanNumber)
          artOrdDelInfo.setSupplierNumber(supplierNumber)
          artOrdDelInfo.setSupplierName(supplierName)
          artOrdDelInfo.setSumAsIs(sumAsIs)
          if (buyingPriceMMS != null) artOrdDelInfo.setBuyingPriceMMS(buyingPriceMMS)
          if (buyingPriceUFM != null) artOrdDelInfo.setBuyingPriceUFM(buyingPriceUFM)
          artOrdDelInfo.setOrderType(orderType)
          if (orderNumber != null) artOrdDelInfo.setOrderNumber(orderNumber)
          artOrdDelInfo.setOrderDate(orderDate)
          artOrdDelInfo.setDeliveryDate(deliveryDate)
          artOrdDelInfo.setDcNumber(dcNumber)

          artOrdDelInfo.setTotalBoxes(totalBoxes)
          if (moq != null) artOrdDelInfo.setMoq(moq)
          if (orderFactor != null) artOrdDelInfo.setOrderFactor(orderFactor)
          artOrdDelInfo.setPackType(packType)

          if (buyingPriceUFM != null && BigDecimal.ZERO.compareTo(buyingPriceUFM) != 0 && sumAsIs != null)
            artOrdDelInfo.setAmount(new BigDecimal(sumAsIs.toString()).setScale(2, BigDecimal.ROUND_HALF_DOWN).multiply(buyingPriceUFM.setScale(2, BigDecimal.ROUND_HALF_DOWN)))
          else if (buyingPriceMMS != null && sumAsIs != null)
            artOrdDelInfo.setAmount(new BigDecimal(sumAsIs.toString()).setScale(2, BigDecimal.ROUND_HALF_DOWN).multiply(buyingPriceMMS.setScale(2, BigDecimal.ROUND_HALF_DOWN)))
          else
            log.error("Both MMS BUBP and updated BUBP are not set")

          store = new ReportsStoreEntity(storeNumber, "", null, quantityAsIs)

          artOrdDelInfo.addStoreData(store)

          added = false
        } else {
          store = new ReportsStoreEntity(storeNumber, "", null, quantityAsIs)

          if (artOrdDelInfo != null) {
            //set the following data (from reports detail table) also here, if not set
            //it could be null because of missing store informations
            if (moq != null && artOrdDelInfo.getMoq() == null)
              artOrdDelInfo.setMoq(moq)
            if (orderFactor != null && artOrdDelInfo.getOrderFactor() == null)
              artOrdDelInfo.setOrderFactor(orderFactor)
            if (buyingPriceUFM != null) {
              if (artOrdDelInfo.getBuyingPriceUFM() == null)
                artOrdDelInfo.setBuyingPriceUFM(buyingPriceUFM)

              if (BigDecimal.ZERO.compareTo(buyingPriceUFM) != 0 && sumAsIs != null)
                 artOrdDelInfo.setAmount(new BigDecimal(sumAsIs.toString()).setScale(2, BigDecimal.ROUND_HALF_DOWN).multiply(buyingPriceUFM.setScale(2, BigDecimal.ROUND_HALF_DOWN)))
            }
            if (totalBoxes != null && artOrdDelInfo.getTotalBoxes() == 0)
              artOrdDelInfo.setTotalBoxes(totalBoxes)

            artOrdDelInfo.addStoreData(store)
          }
        }
      }
      if (artOrdDelInfo != null && !added) {
        rptsRsltEntyLst.+=(artOrdDelInfo)
        added = true
      }
    } catch {
      case e: Exception => log.error("Error in getSoqData call",e)
    } finally {
      if (soqQuery != null) soqQuery.close()
      if (rs != null) rs.close()
    }
    rptsRsltEntyLst
  }

  /** Get AllStores from StoreInfoMap*/
  def getAllStores(): ListBuffer[Int] = {
    val storesLst = ListBuffer[Int]()
    try {
      val storeMD = RootApp.proxyMD.getStoreInfoMap()
      storeMD.map(ele => storesLst.+=(ele._2.stNr)) // end of foreach
    } catch {
      case e: Exception => {
        log.error("Store related In memory data not loaded.Please contact Administrator")
        throw e
      }
    }
    storesLst.sorted
  } //end of getAllStores

  /**Pre Report Genarated Process*/
  def preRptGenProcess(con: Connection): Int = {
    var cStmt1: CallableStatement = null
    var cStmt2: CallableStatement = null
    var rs: ResultSet = null
    var rptNumb: Int = 0
    try {
      cStmt1 = con.prepareCall("{call zb050k01.set_report_parameters(?,?,?,?,?,?,?,?,?,?,?,?,?)}")
      if (rptsEnty.rType.trim().equals("PAXD Order"))
        cStmt1.setString(1, RootAppConstants.REPORT_TYPE_PAXD)
      else
        cStmt1.setString(1, RootAppConstants.REPORT_TYPE_SOQ)
      if (rptsEnty.sl != 0)
        cStmt1.setInt(2, RootApp.vl_HierLfd)
      else
        cStmt1.setInt(2, 0)

      if (rptsEnty.dcNo != 0)
        cStmt1.setInt(3, rptsEnty.dcNo)
      else
        cStmt1.setInt(3, 0)

      if (rptsEnty.puar != 0)
        cStmt1.setInt(4, rptsEnty.puar)
      else
        cStmt1.setInt(4, 0)

      if (rptsEnty.assrt != null && !rptsEnty.assrt.trim().equals(""))
        cStmt1.setInt(5, getProjectId(con).toInt)
      else
        cStmt1.setInt(5, 0)

      cStmt1.setString(6, rptsEnty.artNos)
      cStmt1.setString(7, rptsEnty.suplrNos)
      cStmt1.setString(8, rptsEnty.stores)

      cStmt1.setBigDecimal(9, new java.math.BigDecimal(0)) //order number

      if (rptsEnty.ordDayFrm != null)
        cStmt1.setDate(10, new java.sql.Date(rptsEnty.ordDayFrm.getTime()))

      if (rptsEnty.ordDayTill != null)
        cStmt1.setDate(11, new java.sql.Date(rptsEnty.ordDayTill.getTime()))
      else
        cStmt1.setDate(11, null)

      if (rptsEnty.delDayFrm != null)
        cStmt1.setDate(12, new java.sql.Date(rptsEnty.delDayFrm.getTime()))
      else
        cStmt1.setDate(12, null)

      if (rptsEnty.delDayTill != null)
        cStmt1.setDate(13, new java.sql.Date(rptsEnty.delDayTill.getTime()))
      else
        cStmt1.setDate(13, null)
      cStmt1.execute()
      //package Aufruf before_report, Datenerstellung mit Ruckgabe
      cStmt2 = con.prepareCall("{? = call zb050k01.before_Report()}")
      // Results
      cStmt2.registerOutParameter(1, java.sql.Types.DECIMAL)
      cStmt2.execute()
      // get results
      rptNumb = cStmt2.getInt(1)
    } catch {
      case e: Exception =>
        log.error("Unable to execute the preRptGenProcess")
        throw e
    } finally {
      if (cStmt2 != null) cStmt2.close()
      if (cStmt1 != null) cStmt1.close()
      if (rs != null) rs.close()
    }
    rptNumb
  }

  /**  Get Project Id*/
  def getProjectId(con: Connection): Long = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var projId: Long = 0
    try {
      pStmt = con.prepareStatement(getProjectIdQuery)
      pStmt.setString(1, rptsEnty.assrt)
      rs = pStmt.executeQuery()
      projId = if (rs.next()) rs.getLong(1) else 0
    } catch {
      case e: Exception => log.error("Unable to fetch the project id")
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    projId

  }

  /**Get Today Order Status of Data*/
  def getTodaysOrdStatData(typ: Integer): ListBuffer[ReportsRsltEntity] = {
    val con = RootApp.datasource.getConnection
    var pStmtBBXD: PreparedStatement = null
    var pSSODist: PreparedStatement = null
    var pStmtDSD: PreparedStatement = null
    var rsBBXD:ResultSet = null
    var rsDSD: ResultSet = null
    var rsSODist: ResultSet = null

    val rptsRsltEntyLst = ListBuffer[ReportsRsltEntity]()
    val tmpArtLst = ListBuffer[Tuple3[Int, Int, Int]]()

    try {
          /*  get store info */
    val storeMD = RootApp.proxyMD.getStoreInfoMap()
      pStmtBBXD = con.prepareStatement(getBBXDOrdDataQuery(typ))
      log.debug("Get BBXD Order Data Query:\n" + getBBXDOrdDataQuery(typ))
      pStmtBBXD.setString(1, RootAppConstants.BBSU_TYP)
      pStmtBBXD.setString(2, RootAppConstants.BBST_TYP)
      pStmtBBXD.setString(3, RootAppConstants.RUSU_TYP)
      pStmtBBXD.setString(4, RootAppConstants.RUST_TYP)

      pStmtDSD = con.prepareStatement(getDSDOrdDataQuery(typ))
      log.debug("Get DSD Order Data Query:\n" + getDSDOrdDataQuery(typ))
      pStmtDSD.setString(1, RootAppConstants.DSD_TYP)
      pStmtDSD.setString(2, RootAppConstants.STOC_TYP)

      pSSODist = con.prepareStatement(getSTOCDISTOrdDataQuery(typ))
      log.debug("Get STOC DIST  Query:\n" + getSTOCDISTOrdDataQuery(typ))

      pSSODist.setString(1, RootAppConstants.STOC_TYP)
      pSSODist.setString(2, RootAppConstants.STAS_TYP)
      pSSODist.setString(3, RootAppConstants.BBST_TYP)
      pSSODist.setString(4, RootAppConstants.PRED_TYP)      
      
      rsBBXD = pStmtBBXD.executeQuery()
      rsDSD = pStmtDSD.executeQuery()
      rsSODist = pSSODist.executeQuery()

      while (rsBBXD.next()) {
        val ordEnty = ReportsRsltEntity(rsBBXD.getInt(4), rsBBXD.getInt(5), rsBBXD.getInt(6), null, null, null, 0)
        ordEnty.setDeliveryDate(rsBBXD.getDate(8))
        if (rsBBXD.getBigDecimal(7) != null) ordEnty.setArticleQuantity(rsBBXD.getBigDecimal(7))

        (rsBBXD.getString(10).compareTo(RootAppConstants.ORDER_STATUS_EXP) == 0 ||
          rsBBXD.getString(10).compareTo(RootAppConstants.ORDER_STATUS_EXP_MDLS) == 0) match {
            case true => ordEnty.setExportMDLS("YES")
            case false => ordEnty.setExportMDLS("NO")
          }

        (rsBBXD.getString(10).compareTo(RootAppConstants.ORDER_STATUS_EXP) == 0 ||
          rsBBXD.getString(10).compareTo(RootAppConstants.ORDER_STATUS_EXP_TD) == 0) match {
            case true => ordEnty.setExportStore("YES")
            case false => ordEnty.setExportStore("NO")
          }

        ordEnty.setFaxStatus(rsBBXD.getString(9))
        
        /*val BBST_TYP = "BBST"
         val BBSU_TYP = "BBSU"
         val RUSU_TYP = "RUSU"
         val RUST_TYP = "RUST"*/
        
         //if(RootAppConstants.RUSU_TYP == 3 || RootAppConstants.RUST_TYP == 4 ) ordEnty.setOrderType(RootAppConstants.RUSH_TYP)
        
        (rsBBXD.getString(13).compareTo(RootAppConstants.RUSU_TYP) == 0 || rsBBXD.getString(13).compareTo(RootAppConstants.RUST_TYP) == 0) match {
          case true => ordEnty.setOrderType(RootAppConstants.RUSH_TYP)
          case false => ordEnty.setOrderType(RootAppConstants.BBXD_TYP)
        }     
        
        /*ordEnty.setOrderType(rsBBXD.getString(13))*/
        ordEnty.setProjectName(rsBBXD.getString(1))
        ordEnty.setSupplierNumber(rsBBXD.getInt(2))
        ordEnty.setSupplierName(rsBBXD.getString(3))
        if (rsBBXD.getBigDecimal(11) != null) ordEnty.setOrderNumber(rsBBXD.getBigDecimal(11))

        ordEnty.setStoreGrName( rsBBXD.getString(12))
        
        rptsRsltEntyLst.+=(ordEnty)

        val tmpArt = (rsBBXD.getInt(4), rsBBXD.getInt(5), rsBBXD.getInt(6))
        tmpArtLst.+=(tmpArt)
      }

      /*DSD order and STOC order */	
      while (rsDSD.next()) {
        val ordEnty = ReportsRsltEntity(rsDSD.getInt(4), rsDSD.getInt(5), rsDSD.getInt(6), null, null, null, 0)
        ordEnty.setDeliveryDate(rsDSD.getDate(8))
        if (rsDSD.getBigDecimal(7) != null) ordEnty.setArticleQuantity(rsDSD.getBigDecimal(7))

        (rsDSD.getString(10).compareTo(RootAppConstants.DSD_ORD_EXPORTED) == 0) match {
          case true => {
            if (rsDSD.getString(12).compareTo(RootAppConstants.STOC_TYP) == 0) {
              ordEnty.setExportStore("YES")
              ordEnty.setExportMDLS("YES")
            } else { // for DSD order 
              ordEnty.setExportStore("YES")
              ordEnty.setExportMDLS("N.A")

        }
          }
          case false => {
            if (rsDSD.getString(12).compareTo(RootAppConstants.STOC_TYP) == 0) {
              ordEnty.setExportStore("NO")
              ordEnty.setExportMDLS("NO")
            } else { // for DSD order 
              ordEnty.setExportStore("NO")
              ordEnty.setExportMDLS("N.A")

            }
          }
        }

        ordEnty.setFaxStatus(rsDSD.getString(9))
        ordEnty.setOrderType(rsDSD.getString(12))
        ordEnty.setProjectName(rsDSD.getString(1))
        ordEnty.setSupplierNumber(rsDSD.getInt(2))
        ordEnty.setSupplierName(rsDSD.getString(3))

        if (rsDSD.getBigDecimal(11) != null) ordEnty.setOrderNumber(rsDSD.getBigDecimal(11))
        if (rsDSD.getBigDecimal(13) != null) ordEnty.setSid(  storeMD.get(rsDSD.getInt(13)).get.stNr    )

        rptsRsltEntyLst.+=(ordEnty)

        val tmpArt = (rsDSD.getInt(4), rsDSD.getInt(5), rsDSD.getInt(6))
        tmpArtLst.+=(tmpArt)
      }

      while (rsSODist.next()) {
        val ordEnty = ReportsRsltEntity(rsSODist.getInt(4), rsSODist.getInt(5), rsSODist.getInt(6), null, null, null, 0)
        ordEnty.setDeliveryDate(rsSODist.getDate(8))
        if (rsSODist.getBigDecimal(7) != null) ordEnty.setArticleQuantity(rsSODist.getBigDecimal(7))

        (rsSODist.getString(9).compareTo(RootAppConstants.STATUS_EXP) == 0 || rsSODist.getString(9).compareTo(RootAppConstants.STATUS_EPR) == 0) match {
          case true => {
            (rsSODist.getString(12)!=null && ( rsSODist.getString(12).compareTo(RootAppConstants.STATUS_UPD) == 0 ||  rsSODist.getString(12).compareTo(RootAppConstants.STATUS_ADD) == 0 || rsSODist.getString(12).compareTo(RootAppConstants.STATUS_PRE_DEL) == 0 )) match {
              case true => ordEnty.setExportMDLS("NO")
              case _ => ordEnty.setExportMDLS("YES")
            }

          }
          case false => ordEnty.setExportMDLS("NO")
        }

        (rsSODist.getString(10).compareTo(RootAppConstants.STATUS_EXP) == 0 || rsSODist.getString(9).compareTo(RootAppConstants.STATUS_EPR) == 0) match {
          case true => {
            (rsSODist.getString(12)!=null && ( rsSODist.getString(12).compareTo(RootAppConstants.STATUS_UPD) == 0 || rsSODist.getString(12).compareTo(RootAppConstants.STATUS_ADD) == 0 || rsSODist.getString(12).compareTo(RootAppConstants.STATUS_PRE_DEL) == 0 ) ) match {
              case true => ordEnty.setExportStore("NO")
              case _ => ordEnty.setExportStore("YES")
            }

          }
          case false => ordEnty.setExportStore("NO")
        }

        ordEnty.setOrderType(RootAppConstants.STOCDIST_TYP)
        ordEnty.setProjectName(rsSODist.getString(1))
        ordEnty.setSupplierNumber(rsSODist.getInt(2))
        ordEnty.setSupplierName(rsSODist.getString(3))
        if (rsSODist.getBigDecimal(11) != null) ordEnty.setOrderNumber(rsSODist.getBigDecimal(11))

        
        rptsRsltEntyLst.+=(ordEnty)

        val tmpArt = (rsSODist.getInt(4), rsSODist.getInt(5), rsSODist.getInt(6))
        tmpArtLst.+=(tmpArt)
      }

      if (rptsRsltEntyLst.size > 0 && tmpArtLst.size > 0) {
        val rsSeq = con.prepareStatement(getNextSeqNumbQuery).executeQuery()
        var seqNumbToPassParamLst: Long = 0
        if (rsSeq.next())
          seqNumbToPassParamLst = rsSeq.getLong("seqId")

        val pStmtSaveTempData = con.prepareStatement(saveTempParamsForParamId)
        tmpArtLst.foreach(tmpData => {
          pStmtSaveTempData.setLong(1, getTempParamId(con))
          pStmtSaveTempData.setLong(2, seqNumbToPassParamLst)
          pStmtSaveTempData.setInt(3, tmpData._1)
          pStmtSaveTempData.setInt(4, tmpData._2)
          pStmtSaveTempData.setInt(5, tmpData._3)
          pStmtSaveTempData.addBatch()
        })
        pStmtSaveTempData.executeBatch()

        val pStmtOrdStatData = con.prepareStatement(getOrderStatusDataQuery)
        log.debug("Get Order Status Data Query:\n" + getOrderStatusDataQuery)
        pStmtOrdStatData.setLong(1, seqNumbToPassParamLst)
        val rsOrdStat = pStmtOrdStatData.executeQuery()
        while (rsOrdStat.next()) {
          rptsRsltEntyLst.foreach(ordEnty => {
            if (ordEnty.avg == ArtVarGeb(rsOrdStat.getInt(1), rsOrdStat.getInt(2), rsOrdStat.getInt(3))) {
              ordEnty.setArticleDescription(rsOrdStat.getString(4) + " " + rsOrdStat.getString(5))
               ordEnty.setArticleVariantDescription(rsOrdStat.getString(4) + " " + rsOrdStat.getString(5))
              if (rsOrdStat.getString(6) != null)
                ordEnty.setBundleDescription(rsOrdStat.getString(6))
            }
          })
        }
        val pStmtDelTempParam = con.prepareStatement(delTempParamQuery)
        pStmtDelTempParam.setLong(1, seqNumbToPassParamLst)
        pStmtDelTempParam.executeUpdate()
      }
      /**Online article description demand*/
      if (rptsRsltEntyLst != null && !rptsRsltEntyLst.isEmpty) setMDArticleAddleInfo4Reports(rptsRsltEntyLst, con)
      
        /* set the store category name */
    setGrName(rptsRsltEntyLst,con)
      
    } catch {
      case e: Exception => {
        log.error("Get Today Order Status of Data() has failed")
        throw e
      }
    } finally {
      if (pStmtBBXD != null) pStmtBBXD.close()
      if (pStmtDSD != null) pStmtDSD.close()
      if (pSSODist != null) pSSODist.close()

      if (rsBBXD != null) rsBBXD.close()
      if (rsDSD != null) rsDSD.close()
      if (rsSODist != null) rsSODist.close()
      
      if (con != null) con.close()
    }
    rptsRsltEntyLst
  }

  /* set the store category name */
  private def setGrName(ordArtLb: ListBuffer[ReportsRsltEntity], con: Connection): Unit = {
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
        ele.storeGrName match {
          case ISLAND_TYP_UI => {
            pStmt.setBigDecimal(1, ele.orderNumber)
            rs = pStmt.executeQuery()
            while (rs.next()) {
              ele.storeGrName_=(  rs.getString("grName")) // QC23477
            } // end of while 
          }
          case MLAND_TYP_UI => {
            pStmt4isSplitAss.setBigDecimal(1, ele.orderNumber)
            rsIsSplit = pStmt4isSplitAss.executeQuery()
            while (rsIsSplit.next()) {
              if (rsIsSplit.getBoolean("isSplit")) ele.storeGrName_=(RootAppConstants.SPLIT_BASIC) else ele.storeGrName_=("")
            } // end of while 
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

  }// end of setGrName  
  
  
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

  /** Set The MD  Article search for Information Report*/

  def setMDArticleAddleInfo4Reports(re: ListBuffer[ReportsRsltEntity], con: Connection) = {
    /**1EGT151323 - ES MCC UFM Online article description*/
    (RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES)) match {
      case true => {
        re.nonEmpty match {
          case true => {
            val mdArts = RootApp.proxyMD.getArticleInfoMap().values.toList
            re.foreach(ele => {
              val enty = mdArts.filter(_.avg == ele.avg)
              enty.nonEmpty match {
                case true => {
                  val mdArt = enty.head
                  ele.setArticleDescription(mdArt.articleDescription)
                  ele.setVariantDescription(mdArt.varDescription)
                  ele.setArticleVariantDescription(mdArt.articleDescription + "" + mdArt.varDescription)
                }
                case false => /* Do nothing*/
              }
            })
          }
          case _ => /* Do nothing*/
        }
      }
      case _ => /* Do nothing*/
      
    }
  }
  /**
   * writes messages to table
   */

  def writeInMsgTable(con: Connection, msgType: String, msg: String, prio: String, sqlErr: String) = {
  
    var cStmt: CallableStatement = null
    try {
      cStmt = con.prepareCall(writeInMsgTbleQry)
      log.debug("WiteInMsgTable Mesg " + msg)
      cStmt.setString(1, msgType)
      cStmt.setString(2, msg)
      cStmt.setString(3, prio)
      cStmt.setString(4, sqlErr)

      cStmt.execute()
    } catch {
      case sqlE: SQLException => {
        log.error("writeInMsgTable() call failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("writeInMsgTable() call failed")
        throw e
      }
    } finally {
      if (cStmt != null) cStmt.close()
    }
  }

  /**Get BBXDOrder Data from query*/
  def getBBXDOrdDataQuery(typ: Int) = {

    var ordTypCondition = "AND bbxd_order_supplier.bestell_status IN('"
    typ match {
      case RootAppConstants.SUPPLIERS_ORDERED =>
        ordTypCondition += RootAppConstants.ORDER_STATUS_ORDERED + "','" + RootAppConstants.ORDER_STATUS_EXP + "','" + RootAppConstants.ORDER_STATUS_EXP_TD + "','" + RootAppConstants.ORDER_STATUS_EXP_MDLS
      case RootAppConstants.SUPPLIERS_NOTIFIED =>
        ordTypCondition += RootAppConstants.ORDER_STATUS_NOTIFIED
      case RootAppConstants.OPEN_ORDERS =>
        ordTypCondition += RootAppConstants.ORDER_STATUS_NEW
    }
    ordTypCondition += "')"

    """SELECT DISTINCT
		 proj.projekt_name,
		 bbxd_order_supplier.lief_nr,
         lief.match_name,
		 bbxd_store_distribution_art.art_nr,
		 bbxd_store_distribution_art.var,
		 bbxd_store_distribution_art.gebi_nr,
		 SUM(bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4),
		 bbxd_order_supplier.liefer_dat,
		 bbxd_order_supplier.fax_status,
		 bbxd_order_supplier.bestell_status,
    	 bbxd_order_supplier.bestell_nr,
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
            bbxd_order_supplier.bestell_typ
            
		 FROM
		 zb_bestellung bbxd_order_store,
		 zb_bestellung bbxd_order_supplier, 
		 zb_bkz_verteilung bbxd_store_distribution_art, 
		 zb_projekte_xd proj,
		 li_lieferant lief
		 WHERE
		 bbxd_order_store.tid = bbxd_store_distribution_art.tid
		 AND bbxd_order_supplier.tid(+) = bbxd_store_distribution_art.tid_lief
		 AND bbxd_order_supplier.projekt_xd_id = proj.projekt_xd_id
		 AND lief.lief_nr = bbxd_order_supplier.lief_nr
		 AND TRUNC(bbxd_order_store.bestell_dat) = TRUNC(sysdate)
		 AND (bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0
		 AND ((bbxd_order_supplier.bestell_typ = ? AND bbxd_order_store.bestell_typ = ?)
		 OR (bbxd_order_supplier.bestell_typ = ? AND bbxd_order_store.bestell_typ = ?)
      )
    
    	""".concat(ordTypCondition).concat("""
    	    
		 GROUP BY proj.projekt_name, bbxd_order_supplier.lief_nr, lief.match_name, bbxd_store_distribution_art.art_nr, bbxd_store_distribution_art.var, bbxd_store_distribution_art.gebi_nr, 
    	    bbxd_order_supplier.liefer_dat, bbxd_order_supplier.fax_status, 
    	    bbxd_order_supplier.bestell_status,bbxd_order_supplier.bestell_nr ,bbxd_order_supplier.bestell_typ,bbxd_order_supplier.status  """)
  }

  /**Get BBXDOrder Data from query*/
  def getSTOCDISTOrdDataQuery(typ: Int) = {

    var ordTypCondition = "AND ( bbxd_store_distribution_art.status_export_store IN('"
    typ match {
      case RootAppConstants.SUPPLIERS_ORDERED =>
        ordTypCondition += RootAppConstants.STATUS_EXP + "','" + RootAppConstants.STATUS_EPR
        ordTypCondition += "') AND   ( bbxd_store_distribution_art.status is null  OR  bbxd_store_distribution_art.status in( '" + RootAppConstants.STATUS_EXP +"' ,'" + RootAppConstants.STATUS_DEL +"'   ) ) ) "
      case RootAppConstants.SUPPLIERS_NOTIFIED =>
        ordTypCondition += RootAppConstants.ORDER_STATUS_NOTIFIED
        ordTypCondition += "') ) "
      case RootAppConstants.OPEN_ORDERS =>
        ordTypCondition += RootAppConstants.ORDER_STATUS_NEW
        ordTypCondition += "') "
        ordTypCondition += " OR  bbxd_store_distribution_art.status IN('"
        ordTypCondition += RootAppConstants.STATUS_UPD + "','" + RootAppConstants.STATUS_ADD+ "','" + RootAppConstants.STATUS_PRE_DEL
        ordTypCondition += "') ) "  
    }
    
 
      
      
    """SELECT DISTINCT
		 proj.projekt_name,
		 bbxd_order_supplier.lief_nr,
		 lief.match_name,
		 bbxd_store_distribution_art.art_nr,
		 bbxd_store_distribution_art.var,
		 bbxd_store_distribution_art.gebi_nr,
		 SUM(bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4),
		 bbxd_order_store.liefer_dat,
    	 bbxd_store_distribution_art.status_export_mdls,
         bbxd_store_distribution_art.status_export_store,
    	 bbxd_order_supplier.bestell_nr,
     	 decode(  bbxd_store_distribution_art.status ,null,'""" + RootAppConstants.STATUS_EXP + """',bbxd_store_distribution_art.status) 
		 FROM
		 zb_bestellung bbxd_order_store,
		 zb_bestellung bbxd_order_supplier, 
		 zb_bkz_verteilung bbxd_store_distribution_art, 
		 zb_projekte_xd proj,
		 li_lieferant lief
		 WHERE
		 bbxd_order_store.tid = bbxd_store_distribution_art.tid
		 AND bbxd_order_supplier.tid(+) = bbxd_store_distribution_art.tid_lief
		 AND bbxd_order_supplier.projekt_xd_id = proj.projekt_xd_id
		 AND lief.lief_nr = bbxd_order_supplier.lief_nr
		 AND TRUNC(bbxd_order_store.bestell_dat) = TRUNC(sysdate)
		 AND ( (bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0 OR letzte_ges_menge > 0 ) 
		 AND ((bbxd_order_supplier.bestell_typ = ? AND ( bbxd_order_store.bestell_typ = ? OR bbxd_order_store.bestell_typ = ?  OR bbxd_order_store.bestell_typ = ?  ) ))
    
    	""".concat(ordTypCondition).concat("""
    	    
		 GROUP BY proj.projekt_name, bbxd_order_supplier.lief_nr, lief.match_name, bbxd_store_distribution_art.art_nr, bbxd_store_distribution_art.var, bbxd_store_distribution_art.gebi_nr, 
    	 bbxd_order_store.liefer_dat,bbxd_store_distribution_art.status_export_store,bbxd_store_distribution_art.status_export_mdls, bbxd_order_supplier.bestell_nr, decode(  bbxd_store_distribution_art.status ,null,'""" + RootAppConstants.STATUS_EXP + """',bbxd_store_distribution_art.status)  """)

  }

  /**Get DSDOrder Data  from Query*/

  def getDSDOrdDataQuery(typ: Int) = {
    var ordTypCondition = "AND dsd_order.bestell_status IN('"
    typ match {
      case RootAppConstants.SUPPLIERS_ORDERED =>
        ordTypCondition += RootAppConstants.DSD_ORD_ORDERED + "','" + RootAppConstants.DSD_ORD_EXPORTED
      case RootAppConstants.SUPPLIERS_NOTIFIED =>
        ordTypCondition += RootAppConstants.DSD_ORD_NOTIFIED
      case RootAppConstants.OPEN_ORDERS =>
        ordTypCondition += RootAppConstants.DSD_ORD_NEW + "','" + RootAppConstants.DSD_ORD_OPEN
    }
    ordTypCondition += "')"

    """SELECT DISTINCT
    	 proj.projekt_name,
    	 dsd_order.lief_nr,
    	 lief.match_name,
    	 dsd_order_art.art_nr,
    	 dsd_order_art.var,
    	 dsd_order_art.gebi_nr,
         decode (dsd_order.bestell_typ,'""" + RootAppConstants.DSD_TYP + """', dsd_order_art.soll_menge
                                      ,'""" + RootAppConstants.STOC_TYP + """',dsd_order_art.bestell_menge,0)  , 
    	 dsd_order.liefer_dat,
    	 dsd_order.fax_status,
    	 dsd_order.bestell_status,
    	 dsd_order.bestell_nr,
         dsd_order.bestell_typ,
         dsd_order.hier_lfd
    	 FROM
    	 zb_bestellung dsd_order,
    	 zb_lief_bestellung dsd_order_art,
    	 zb_projekte_xd proj,
    	 zb_projektartikel_xd proj_art,
    	 li_lieferant lief
    	 WHERE
    	 dsd_order.tid = dsd_order_art.tid
    	 AND proj.projekt_xd_id = proj_art.projekt_xd_id
    	 AND proj_art.projektartikel_xd_id = dsd_order_art.projektartikel_xd_id
    	 AND lief.lief_nr = dsd_order.lief_nr
    	 AND TRUNC(dsd_order.bestell_dat) = TRUNC(sysdate)
    	 AND (  dsd_order_art.soll_menge > 0 OR  dsd_order_art.bestell_menge > 0 ) 
    	 AND ( dsd_order.bestell_typ = ? OR  dsd_order.bestell_typ  = ? )
      
      """.concat(ordTypCondition).concat(

      """GROUP BY proj.projekt_name, dsd_order.lief_nr, lief.match_name, dsd_order_art.art_nr, dsd_order_art.var, dsd_order_art.gebi_nr, dsd_order_art.soll_menge, dsd_order.liefer_dat, dsd_order.fax_status, dsd_order.bestell_status, dsd_order.bestell_nr,dsd_order.bestell_typ,dsd_order_art.bestell_menge, dsd_order.hier_lfd 
    	 ORDER BY dsd_order.bestell_typ, dsd_order.lief_nr, dsd_order_art.art_nr, dsd_order_art.var, dsd_order_art.gebi_nr""")
  }

  /**  Get Temporary Parameter ID*/
  def getTempParamId(con: Connection): Long = {
    val rs = con.prepareStatement(getNextTempParamIdQuery).executeQuery()
    rs.next() match {
      case true => rs.getLong("tempParamId")
      case false => 0
    }
  }

  /**  Get Deviation List Data Query*/
  def getDevListQuery = {
    log.debug("get Articles Query :" + getArticleQuery)
    log.debug("get Stores Query :" + getStoreQuery)
    log.debug("get Sales Query :" + getSalesQuery)

    """SELECT sales.bestell_dat, sales.liefer_dat,
             art.art_nr, art.var, art.gebi_nr, 
             art.art_bez, art.variant_text, art.gebi, art.packtype, 
             sales.subsys_art_nr, stores.bkz, sales.soll_menge, 
             sales.akt_menge 
    		,sales.dcnr
        FROM 
              ( """ + getArticleQuery + """ ) art,
    			( """ + getStoreQuery + """ ) stores,
    		    ( """ + getSalesQuery + """ ) sales 
    	 WHERE		  art.art_nr = sales.art_nr 
    		  	  AND art.var = sales.var 
    		  	  AND art.gebi_nr = sales.gebi_nr 
    		  	  AND stores.hier_lfd  =  sales.hier_lfd 
    ORDER BY sales.bestell_dat, 
             sales.liefer_dat, 
             art.art_nr, 
             art.var, 
             art.gebi_nr, 
    		 sales.dcnr,
             stores.bkz, 
             sales.subsys_art_nr NULLS LAST """ //subsys_art_nr is in end because DSD orders doesnot have this info

  }

  /**Get Paxd Order Query*/

  def getPaxdQuery = {
    """
    SELECT lief_nr, bestell_nr, liefer_tag,
		 art_nr, var, gebi_nr, art_bez, variant_text, gebi, uc4_verp_art, subsys_art_nr, ean, bkz store,
		 NVL(akt_menge_1 + akt_menge_2 + akt_menge_3 + akt_menge_4, 0) as_is, NVL(sum_as_is, 0), bubp
		 FROM zb_t_reports_master_xd
		 LEFT JOIN zb_t_reports_detail_xd USING (repo_master_id)
		 WHERE repo_nr = ?
		 GROUP BY lief_nr, liefer_tag, bestell_nr, art_nr, var, gebi_nr, art_bez, variant_text, gebi, uc4_verp_art, subsys_art_nr, ean, bkz, NVL(akt_menge_1 + akt_menge_2 + akt_menge_3 + akt_menge_4,0), NVL(sum_as_is, 0), bubp
		 ORDER BY lief_nr, liefer_tag, bestell_nr, art_nr, var, gebi_nr, bkz
				  
    """
  }

  /**  Get Stock Order Quantity Query*/

  def getSoqQuery = {
    """
    SELECT repo_nr, repo_master_id,
	     art_nr, var, gebi_nr, art_bez, variant_text, gebi, uc4_verp_art, subsys_art_nr, ean, lief_nr, lief_name, bkz store,
  	     NVL(SUM(akt_menge_1 + akt_menge_2 + akt_menge_3 + akt_menge_4), 0) as_is, NVL(sum_as_is, 0), bubp, 
		 bestell_typ, bestell_nr, bestell_tag, liefer_tag, NVL(sum_as_is, 0) / DECODE(order_faktor, NULL, miab_menge, 0, 1, order_faktor) as total_boxes, ek_preis_eur, miab_menge, order_faktor, lager_lief_nr
		 FROM zb_t_reports_master_xd
		 LEFT JOIN zb_t_reports_detail_xd USING (repo_master_id)
		 WHERE repo_nr = ?
		 AND (bestell_typ != 'DSD' OR sum_as_is > 0)
		 GROUP BY repo_nr, repo_master_id, bestell_typ, bestell_nr, art_nr, var, gebi_nr, bestell_tag, liefer_tag,
		 art_bez, variant_text, gebi, uc4_verp_art,
		 subsys_art_nr, ean, lief_nr, lief_name, bubp, bkz, NVL(sum_as_is, 0), ek_preis_eur, miab_menge, order_faktor, lager_lief_nr
		 ORDER BY bestell_typ, bestell_nr, art_nr, var, gebi_nr, bestell_tag, liefer_tag,lager_lief_nr,bkz
					
    """
  }

  /**  Get Article Query*/

  def getArticleQuery = {

    var params = ""
    if (rptsEnty.assrt != null && !rptsEnty.assrt.trim().equals(""))
      params.+=(" AND p.projekt_xd_id = ? ")
    if (rptsEnty.puar != 0)
      params.+=(" AND e.eksg = ? ")
    if (rptsEnty.artNos != null && !rptsEnty.artNos.trim().equals(""))
      params.+=(" AND INSTR(?,','|| pa.art_nr||',') > 0 ")

    """SELECT pa.art_nr, pa.var, pa.gebi_nr, a.art_bez, 
           v.sorten_text || ' ' || v.groessen_text variant_text, g.gebi gebi, 
           kg.uc4_verp_art packtype 
      FROM zb_projekte_xd p, 
           zb_projektartikel_xd pa, 
           zb_eksg_xd e, 
           ma_ww_dat a, 
           ma_var_dat v, 
           ma_gebinde g, 
           ma_gebi_log_dat kg 
     WHERE p.projekt_xd_id = pa.projekt_xd_id 
       AND e.eksg_xd_id = p.eksg_xd_id 
       AND a.art_nr = pa.art_nr 
       AND v.art_nr = pa.art_nr 
       AND v.var = pa.var 
       AND g.art_nr = pa.art_nr 
       AND g.gebi_nr = pa.gebi_nr 
       AND kg.art_nr = pa.art_nr 
       AND kg.gebi_nr = pa.gebi_nr """.concat(params).concat(
      """ AND TRUNC (SYSDATE) BETWEEN p.zeitr_von AND p.zeitr_bis 
       AND TRUNC (SYSDATE) BETWEEN pa.gueltig_ab AND pa.gueltig_bis 
       AND TRUNC (SYSDATE) BETWEEN kg.gueltig_ab AND kg.gueltig_bis 
       AND TRUNC (SYSDATE) BETWEEN v.gueltig_ab AND v.gueltig_bis 
       AND TRUNC (SYSDATE) BETWEEN a.gueltig_ab AND a.gueltig_bis """)

  }

  /**  Get Store Query*/

  def getStoreQuery = {
    var params = ""
    if (rptsEnty.sl != 0)
      params.+=(" AND vl.hier_lfd  in (select hier_lfd from zb_vl where zb_vl.kz_aktiv=1) ")
    if (rptsEnty.stores != null && !rptsEnty.stores.trim().equals(""))
      params.+=(" AND INSTR(?,','|| st.bkz||',') > 0 ")

    """SELECT vl.vl, st.bkz, st.hier_lfd 
      FROM rt_vl2 vl, zb_rt_bkz2_view st 
     WHERE vl.vl = st.vl 
       AND NVL (st.kz_bkz_art, 0) = 0 
       AND NVL (st.kz_schliessung, 0) = 0 
       AND st.kz_wws != 899 
       AND st.bkz != c02k01.c02p02_get_par_n ('ZB', 'SIEBEL_STORE', 555) 
       AND TRUNC (SYSDATE) BETWEEN vl.gueltig_ab AND vl.gueltig_bis 
       AND TRUNC (SYSDATE) BETWEEN 
      st.gueltig_ab AND st.gueltig_bis""".concat(params).concat(" ORDER BY st.bkz ")

  }

  /**Get Sales Query*/

  def getSalesQuery = {

    var params1 = ""
    if ((rptsEnty.ordDayFrm != null && !rptsEnty.ordDayFrm.toString().trim().equals("")) || (rptsEnty.ordDayTill != null && !rptsEnty.ordDayTill.toString().trim().equals("")))
      params1.+=(" AND s.bestell_dat BETWEEN TRUNC(?) AND TRUNC(?) ")
    if ((rptsEnty.delDayFrm != null && !rptsEnty.delDayFrm.toString().trim().equals("")) || (rptsEnty.delDayTill != null && !rptsEnty.delDayTill.toString().trim().equals("")))
      params1.+=(" AND s.liefer_dat BETWEEN TRUNC(?) AND TRUNC(?) ")
    if (rptsEnty.artNos != null && !rptsEnty.artNos.trim().equals(""))
      params1.+=(" AND INSTR(?,','|| sa.art_nr||',') > 0 ")
    if (rptsEnty.dcNo != 0)
      params1.+=(" AND s.lager_lief_nr = ? ")

    var params2 = ""
    if ((rptsEnty.ordDayFrm != null && !rptsEnty.ordDayFrm.toString().trim().equals("")) || (rptsEnty.ordDayTill != null && !rptsEnty.ordDayTill.toString().trim().equals("")))
      params2.+=(" AND o.bestell_dat BETWEEN TRUNC(?) AND TRUNC(?) ")
    if ((rptsEnty.delDayFrm != null && !rptsEnty.delDayFrm.toString().trim().equals("")) || (rptsEnty.delDayTill != null && !rptsEnty.delDayTill.toString().trim().equals("")))
      params2.+=(" AND o.liefer_dat BETWEEN TRUNC(?) AND TRUNC(?) ")
    if (rptsEnty.artNos != null && !rptsEnty.artNos.trim().equals(""))
      params2.+=(" AND INSTR(?,','|| oa.art_nr||',') > 0 ")
    if (rptsEnty.dcNo != 0)
      params2.+=(" AND o.lager_lief_nr = ? ")

    """SELECT s.bestell_dat, s.liefer_dat, sa.art_nr, sa.var, sa.gebi_nr, 
           sa.subsys_art_nr, s.hier_lfd, 
           NVL (soll_menge_1 + soll_menge_2 + soll_menge_3 + soll_menge_4,0) soll_menge, 
           NVL (akt_menge_1 + akt_menge_2 + akt_menge_3 + akt_menge_4, 0) akt_menge ,s.lager_lief_nr dcnr 
      FROM zb_bestellung s, zb_bkz_verteilung sa 
     WHERE s.tid = sa.tid """.concat(params1).concat(""" UNION ALL 

    SELECT o.bestell_dat, o.liefer_dat, oa.art_nr, oa.var, oa.gebi_nr, 
           oa.subsys_art_nr, o.hier_lfd, 0 soll_menge, oa.soll_menge AS akt_menge , o.lager_lief_nr dcnr 
      FROM zb_bestellung o, zb_lief_bestellung oa 
     WHERE o.tid = oa.tid AND o.bestell_typ = 'DSD' """).concat(params2)

  }

  val getProjectIdQuery = """  SELECT projekt_xd_id  FROM zb_projekte_xd  WHERE projekt_name=? """

  val delTempParamQuery = """ delete from ZB_T_TEMP_PARAMETER t where t.parameter_id = ? """

  val getNextSeqNumbQuery = """SELECT HBV_SEQ01.NEXTVAL AS seqId FROM dual"""

  val getNextTempParamIdQuery = """SELECT HBU_SEQ01.NEXTVAL AS tempParamId FROM dual"""

  val saveTempParamsForParamId = """ insert into ZB_T_TEMP_PARAMETER(TEMP_PARAMETER_ID,PARAMETER_ID,INT_PARAM_1,INT_PARAM_2,INT_PARAM_3) values(?,?,?,?,?)"""

  val getOrderStatusDataQuery = """ SELECT 
    						article.art_nr, 
    						article.var, 
    						article.gebi_nr, 
    						article.art_bez,
    						article.var_bez,
  							article.gebi
							 FROM 
    						zb_artikel_view article, 
    						zb_t_temp_parameter param
							 WHERE 
    						 article.art_nr = param.int_param_1
							 AND article.var = param.int_param_2
							 AND article.gebi_nr = param.int_param_3
							 AND article.kz_ek = 1
							 AND (TRUNC(sysdate) BETWEEN article.maj_gueltig_ab AND article.maj_gueltig_bis)
							 AND (TRUNC(sysdate) BETWEEN article.mam_gueltig_ab AND article.mam_gueltig_bis)
							 AND (TRUNC(sysdate) BETWEEN article.max_gueltig_ab AND article.max_gueltig_bis)
							 AND param.parameter_id = ?
							 ORDER BY article.art_nr, article.var, article.gebi_nr
    """
  val writeInMsgTbleQry = """{call ZB010K01.log_msg(?,?,?,?)}"""

}