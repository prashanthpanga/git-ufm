package net.metrosystems.ufm.common.webservice.vto
import scala.collection.JavaConversions.asJavaList
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.{ RootApp, RootAppConstants }
import java.sql.{ Connection, PreparedStatement, ResultSet, CallableStatement, SQLException }
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import java.util.Date
import net.metrosystems.ufm.common.util.MRPUtils
import java.math.{ BigDecimal => JBigDecimal, RoundingMode, BigInteger => JBigInteger }
import scala.math.BigInt.javaBigInteger2bigInt
import java.math.{ BigDecimal, BigInteger }
import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
import java.sql.Types
import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
import net.metrosystems.ufm.generalparameter.entity.OrderReportsTabGlue
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
class VTOOrdersGlue {

  val vtoOrders = new VTOOrders()
  val orGlue = new OrderReportsTabGlue()
  val actualParamConfig = orGlue.loadOrderReportsParam()
  val slHierarchyNr = JBigInteger.valueOf(RootApp.vl_HierLfd)
  private var resend = false
  private var ordType=""
  private var lief= -1
  
  def isValidOrder(ord:Long) : (Boolean,String,String)={
    var con: Connection = null
     
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var valid=false
    var msg1=""
    var msg2=""
    
    try{
      con = RootApp.datasource.getConnection
        pStmt = con.prepareStatement(checkOrder)
        pStmt.setLong(1, ord)
        rs = pStmt.executeQuery()
      if (rs.next()) {
        val best_status=rs.getString("bestell_status")
        val ordType = rs.getString("ordType")
        val supplier = rs.getInt("lief_nr")
        val delDay = rs.getDate("delDay")
        valid= true
        if(best_status=="NEW" || best_status=="IWO") msg1=RootAppConstants.WS_ORDER_NEW
         if(DateUtil.isHistoryDate(DateUtil.toUtilDate(delDay))) msg1=RootAppConstants.WS_HISTORY_ORD 
        this.ordType=ordType
        val listOfVTOSuppliers = getVTOSuppList(con)
        if(!listOfVTOSuppliers.contains(supplier)) msg1=RootAppConstants.WS_NOT_VTO_SUPP
        lief=supplier
      }else{
        msg2=RootAppConstants.WS_ORD_NOT_EXIST
      }
      
    }  catch {
      case sqlE: SQLException => log.error("isValidOrder() operation is  failed:", sqlE); con.rollback()
      case e: Exception       => log.error("isValidOrder() operation is failed:", e); con.rollback()
    } finally {
      if (con != null) con.close()
      if(pStmt!=null) pStmt.close()
    }
    (valid ,msg1,msg2)
  }
  
  def getOrderDetails(ord:Long):VTOOrders ={
    log.info("VTOOrders Call getOrderDetails for order ....: " + ord)
    val order = getOrdersForSupplier(lief,true,ord)
    log.info("VTOOrders Call getOrderDetails end . - Order fetched="+order.getOrders.size)
    order
  }
  
  
  def getOrdersForSupplier(supplierNo: Int, resend: Boolean = false,ord:Long= -1): VTOOrders = {
    log.info("VTOOrders Call getOrdersForSupplier ....: " + supplierNo)
    val listOfVTOOrders = new ListBuffer[VTOOrderEntity]()
    var allVTOOrders: VTOOrders = {vtoOrders.setOrders(asJavaList(List())); vtoOrders}
    var con: Connection = null
    this.resend = resend
	var singOrderList=new ListBuffer[VTOOrderEntity]()
    try {    
      con = RootApp.datasource.getConnection
      con.setAutoCommit(false)
      lazy val artMd = RootApp.proxyMD.getArticleInfoMap(DateUtil.getNextDayDate(new Date()))
      val listOfVTOSuppliers = getVTOSuppList(con)
      if(resend) log.info("Request for resend all orders... " + supplierNo)
      /**
       * Initially validating the supplier  number
       * whether it is valid VTO supplier or not
       * If valid VTO Supplier further process continued
       * otherwise returned empty orders list
       */
      allVTOOrders = (listOfVTOSuppliers.contains(supplierNo)) match {
        case true => {
          val startTime = DateUtil.getLogTime
          log.info("Start getHoGln....Call=> " + System.currentTimeMillis())
          val hoGln = getHoGln(con)
          log.info("End getHoGln....Call=>   " + System.currentTimeMillis())

          if(ord != -1){
            if(ordType=="BBSU" || ordType=="RUSU")
              singOrderList = buildBBXDRushData(supplierNo, hoGln, listOfVTOOrders, artMd, con,ord)
            else if(ordType=="DSD" )singOrderList  = getDSDOrders(supplierNo, hoGln, listOfVTOOrders, artMd, con,ord)
            else singOrderList = getStockOrders(supplierNo, hoGln, listOfVTOOrders, artMd, con,ord)
            
            vtoOrders.setOrders(asJavaList(singOrderList.toList))
            vtoOrders
          } else {
          log.info("Start getBBXDAndRUSHOrders ...Call=> " + System.currentTimeMillis())
          val listOfBBXDAndRUSH = buildBBXDRushData(supplierNo, hoGln, listOfVTOOrders, artMd, con)
          log.info("end getBBXDAndRUSHOrders ...Call=>   " + System.currentTimeMillis())
          
          log.info("Start getDSDOrders ...Call=> " + System.currentTimeMillis())
          val listOfBBXDAndRUSHAndDSDOrders = getDSDOrders(supplierNo, hoGln, listOfBBXDAndRUSH, artMd, con)
          log.info("end getDSDOrders ...Call=>   " + System.currentTimeMillis())

          log.info("Start getStockOrders ...Call=> " + System.currentTimeMillis())
          val listOfAllOrders = getStockOrders(supplierNo, hoGln, listOfBBXDAndRUSHAndDSDOrders, artMd, con)
          log.info("end getStockOrders ...Call=>   " + System.currentTimeMillis())
          log.info("VTOOrders Call end ..."+ DateUtil.getLogDuration(startTime) +" - No.of Orders fetched="+listOfAllOrders.size)
          
          vtoOrders.setOrders(asJavaList(listOfAllOrders.toList))
          vtoOrders
		  }
        }
        case false => allVTOOrders
      }
     con.commit()
    } catch {
      case sqlE: SQLException => log.error("getOrdersForSupplier() operation is  failed:", sqlE); con.rollback()
      case e: Exception       => log.error("getOrdersForSupplier() operation is failed:", e); con.rollback()
    } finally {
      if (con != null) con.close()
    }
    allVTOOrders
  }

  /**
   * add BBXD, RUSH orders in the list
   * each order having both header and lines data
   * add all update orders to same list
   * reset the WWS status to original for the orders
   * insertion/update record in ZB_t_export_steuerung_xd for BBXD, RUSH & BBXDDSD types
   * update bestellung_xd_id from 1 to 2 in the transaction tables for updated orders
   */
  def buildBBXDRushData(supplierNo: Int, hoGln: String, listOfVTOOrders: ListBuffer[VTOOrderEntity],
                           artMd: HashMap[ArtVarGeb, ArticleInfoEntity], con: Connection,ord:Long= -1) = {
    
    
    var previousOrderNo = 0L
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var headerEnty: VTOOrderHeaderEntity = null
    val articleEntityList = ListBuffer[VTOArticleEntity]()
    val lineEntyList = ListBuffer[VTOOrderLineEntity]()
    
     try {
       val paxdSupplierList = getPaxdSupplierList(con)
       val isPaxd = if (paxdSupplierList.size > 0) paxdSupplierList.contains(supplierNo) else false
       val projectIdList=getBbxdDsdProjList(con) 
       
      log.debug("qryForBBXDAndRUSH :" + qryForBBXDAndRUSH)
      pStmt = if(!resend)con.prepareStatement(qryForBBXDAndRUSH) else  con.prepareStatement(resendXDocOrdersQry(ord))
      pStmt.setInt(1, supplierNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val projectId = rs.getLong("projectId")
        val puar = rs.getInt("eksg")
        val orderDay = rs.getDate("ordDate")
        val deliveryDate = rs.getDate("liefer_dat")
        val dcNo = rs.getInt("dcNr")
        val orderNo = rs.getLong("orderNo")
        
        val tid = rs.getLong("tid")
        val stHierLfd = rs.getInt("hier_lfd")
        
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("var")
        val gebiNr = rs.getInt("gebiNr")
        
        val actualQty = rs.getBigDecimal("orderQty")
        val buyingPriceEuro = rs.getBigDecimal("price")
        val mrp = rs.getBigDecimal("mrp")
        val vat = rs.getBigDecimal("vat")
        val status = rs.getInt("status")
        val ordType = rs.getString("ordTyp")
        val cot = rs.getInt("cot")
        val storeILNNumber =rs.getInt("miab_menge")
        val bestellung_xd_id =(if(!resend) rs.getInt("bestellung_xd_id") else 0)
        val subSysNo = rs.getInt("subsys_art_nr")
        val artId = ArtVarGeb(artNr, varNr, gebiNr)
        val (sortText, grossenText, artDesc) = artMd.get(artId) match {
          case Some(x) => (x.sortText, x.sizeText, x.articleDescription)
          case None    => ("", "", "")
        }
        
        val newDeliveryDc = getDeliverDayDc(dcNo,supplierNo)
        val iln_warenempfaenger = getiln_warenempfaengerNumber(con, if(newDeliveryDc != 0)newDeliveryDc else dcNo, deliveryDate)
        if (previousOrderNo != orderNo) {
          if (lineEntyList != null && !lineEntyList.isEmpty) {
            val vtoOrderEnty = new VTOOrderEntity()
            vtoOrderEnty.setHeaderDataEntity(headerEnty)
            vtoOrderEnty.setLineDataEntity(asJavaList(lineEntyList.toList));
            listOfVTOOrders += (vtoOrderEnty);
            lineEntyList.clear()
          }

          val deliverDateForSupplier = calLeadtimeCorrDelDateForDC(dcNo, deliveryDate, con)
          val EdiKzNdiln_warenlieferant = getEdiKzNdiln_warenlieferant(con, supplierNo, deliveryDate)
          val iln_warenlieferant = EdiKzNdiln_warenlieferant._2
          headerEnty = getExportProducerHeader(iln_warenlieferant, iln_warenempfaenger, if(!isPaxd) null else storeILNNumber.toString(),
            supplierNo, orderNo, deliverDateForSupplier, hoGln, stHierLfd, isPaxd, false, con)
          previousOrderNo = orderNo
        }

        val priceType = getPriceType(puar, con)

        val lineEnty = getOrderLineData(iln_warenempfaenger, artNr, varNr, gebiNr, orderNo, supplierNo, dcNo,
          slHierarchyNr, actualQty, buyingPriceEuro, mrp, vat, orderDay, deliveryDate, ordType, priceType,
          subSysNo, if(null==sortText) "" else sortText, if(null==grossenText) "" else grossenText, artDesc, con)
        lineEntyList += (lineEnty)

        val vtoArtEnty = VTOArticleEntity(projectId, puar, orderNo, ordType, cot, artNr, varNr, gebiNr,
          tid, 0, supplierNo, dcNo, status, stHierLfd, orderDay, deliveryDate,"", bestellung_xd_id)
        articleEntityList += (vtoArtEnty)
      } // end of while
      if (rs.isAfterLast()) {
        if (lineEntyList != null && !lineEntyList.isEmpty) {
          val vtoOrderEnty = new VTOOrderEntity()
          vtoOrderEnty.setHeaderDataEntity(headerEnty)
          vtoOrderEnty.setLineDataEntity(asJavaList(lineEntyList.toList));
          listOfVTOOrders += (vtoOrderEnty);
          lineEntyList.clear()
        }
      }

      

      if (!resend) { // in case of resend of all orders , status updates and exports are not needed
        val updateOrderVTOEntyList = getAllUpdateOrders4BBxDRush(listOfVTOOrders, hoGln, supplierNo, artMd, con,isPaxd)
        statusUpdate4BBXDRush(articleEntityList, con)
        updateBestxd_id4Resend(articleEntityList, updateHeadStatus, con)
        updateHeaderStatusForBBXDRUSHAndSTOC(updateOrderVTOEntyList, con)
        updateStatusForBBXDRUSHOrders(updateOrderVTOEntyList, con)
        
        val bbsuMap = articleEntityList.filter(ele => (ele.ordType == RootAppConstants.BBSU_TYP) && (ele.dsdHierLfd == 0 || isPaxd) && (ele.bestell_xd_id != 3))
          .groupBy(ele => (ele.projecktId, ele.cot, ele.orderDate, ele.expNr, ele.deliveryDate))
        bbsuMap.foreach(ele => {
          exportControlForBBXD(ele._1._1, 1, ele._1._4, ele._1._3, ele._1._5, ele._1._2, false, con)
          exportControlForBBXD(ele._1._1, 4, ele._1._4, ele._1._3, ele._1._5, ele._1._2, false, con)
        })

        val bbxdDSDMap = articleEntityList.filter(ele => (ele.ordType == RootAppConstants.BBSU_TYP) && (projectIdList.contains(ele.projecktId ))&& (ele.bestell_xd_id != 3))
          .groupBy(ele => (ele.projecktId, ele.cot, ele.orderDate, ele.expNr, ele.deliveryDate))
        bbxdDSDMap.foreach(ele => {
          exportControlForBBXD(ele._1._1, 20, ele._1._4, ele._1._3, ele._1._5, ele._1._2, true, con)
        })

        val rusuMap = articleEntityList.filter(ele => ele.ordType == RootAppConstants.RUSU_TYP && ele.bestell_xd_id != 3)
          .groupBy(ele => (ele.projecktId, ele.puar, ele.supplierNo, ele.dcNo, ele.orderDate, ele.deliveryDate))
        rusuMap.foreach(ele => {
          exportControl(ele._1._1, slHierarchyNr.toInt, ele._1._2, ele._1._3, ele._1._4, ele._1._5, ele._1._6, 8, 0,  con)
          exportControl(ele._1._1, slHierarchyNr.toInt, ele._1._2, ele._1._3, ele._1._4, ele._1._5, ele._1._6,  9, 0, con)
        })

        val bbsuUpdateOrdMap = updateOrderVTOEntyList.filter(ele => (ele.ordType == RootAppConstants.BBSU_TYP))
          .groupBy(ele => (ele.projecktId, ele.cot, ele.orderDate, ele.expNr, ele.deliveryDate))
        bbsuUpdateOrdMap.foreach(ele => {
          exportControlForBBXD(ele._1._1, 4, ele._1._4, ele._1._3, ele._1._5, ele._1._2, false, con)
        })

        val rusuUpdateOrdMap = updateOrderVTOEntyList.filter(ele => ele.ordType == RootAppConstants.RUSU_TYP)
          .groupBy(ele => (ele.projecktId, ele.puar, ele.supplierNo, ele.dcNo, ele.orderDate, ele.deliveryDate))
        rusuUpdateOrdMap.foreach(ele => {
          exportControl(ele._1._1, slHierarchyNr.toInt, ele._1._2, ele._1._3, ele._1._4, ele._1._5, ele._1._6, 9, 0,  con)
        })
        
      } // resend if clause end
    } catch {
      case sqlE: SQLException => log.error("buildBBXDRushData() operation is  failed:", sqlE)
      case e: Exception       => log.error("buildBBXDRushData() operation is failed:", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    listOfVTOOrders
  }
  

 /**
   * add DSD orders in the same list having BBXD, RUSH orders already
   * each order having both header and lines data
   * reset the WWS status to original for the orders
   * insertion/update record in ZB_t_export_steuerung_xd  for DSD type
   */
  def getDSDOrders(supplierNo: Int, hoGln: String, listOfVTOOrders: ListBuffer[VTOOrderEntity],
      artMd: HashMap[ArtVarGeb, ArticleInfoEntity], con: Connection,ord:Long= -1) = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var previousOrderNo = 0L
    var headerEnty: VTOOrderHeaderEntity = null
    val lineEntyList = ListBuffer[VTOOrderLineEntity]()
    val articleEntityList = ListBuffer[VTOArticleEntity]()
    try {
      pStmt = con.prepareStatement(qryForDSDOrders(ord))
      pStmt.setInt(1, supplierNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val projectId = rs.getLong("projectId")
        val puar = rs.getInt("eksg")
        val ordType = rs.getString("ordType")
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val gebiNr = rs.getInt("gebiNr")
        val orderDay = rs.getDate("orderDate")
        val deliveryDate = rs.getDate("deliveryDate")
        val orderNo = rs.getLong("orderNo")
        val stHierLfd = rs.getInt("stHierLfd")
        val sid = rs.getInt("sid")
        val actualQty = rs.getBigDecimal("orderQty")
        val buyingPriceEuro = rs.getBigDecimal("price")
        val mrp = rs.getBigDecimal("mrp")
        val vat = rs.getBigDecimal("vat")
        val tid = rs.getLong("tid")
        val cot = rs.getInt("cot")
        val supplierNo = rs.getInt("supplier")
        val subSysNo = rs.getInt("subsys_art_nr")
        val status = 0
        val bestellung_xd_id =(if(!resend) rs.getInt("bestellung_xd_id") else 0)
        val artId = ArtVarGeb(artNr, varNr, gebiNr)
        val (sortText, grossenText, artDesc) = artMd.get(artId) match {
          case Some(x) => (x.sortText, x.sizeText, x.articleDescription)
          case None    => ("", "", "")
        }
        val iln_warenempfaenger = getiln_warenempfaengerNumber(con, 0, deliveryDate)
        if (previousOrderNo != orderNo) {
          if (lineEntyList != null && !lineEntyList.isEmpty) {
            val vtoOrderEnty = new VTOOrderEntity()
            vtoOrderEnty.setHeaderDataEntity(headerEnty)
            vtoOrderEnty.setLineDataEntity(asJavaList(lineEntyList.toList));
            listOfVTOOrders += (vtoOrderEnty);
            lineEntyList.clear()
          }
          val EdiKzNdiln_warenlieferant = getEdiKzNdiln_warenlieferant(con, supplierNo, deliveryDate)
          val iln_warenlieferant = EdiKzNdiln_warenlieferant._2
          val storeILNNumber = getStoreILN(sid, con)
          headerEnty = getExportProducerHeader(iln_warenlieferant, iln_warenempfaenger, storeILNNumber.toString,
            supplierNo, orderNo, deliveryDate, hoGln, stHierLfd, false, true, con)
          previousOrderNo = orderNo
        }

        val priceType = getPriceType(puar, con)

        val lineEnty = getOrderLineData(iln_warenempfaenger, artNr, varNr, gebiNr, orderNo, supplierNo, 0, slHierarchyNr,
          actualQty, buyingPriceEuro, mrp, vat, orderDay, deliveryDate, ordType, priceType, subSysNo,
          if(null==sortText) "" else sortText, if(null==grossenText) "" else grossenText, artDesc, con)
        lineEntyList += (lineEnty)

        val vtoArtEnty = VTOArticleEntity(projectId, puar, orderNo, ordType, cot, artNr, varNr, gebiNr, tid, 0L, supplierNo,
          0, status, stHierLfd, orderDay, deliveryDate, "", bestellung_xd_id)
        articleEntityList += (vtoArtEnty)

      }
      if (rs.isAfterLast()) {
        if (lineEntyList != null && !lineEntyList.isEmpty) {
          val vtoOrderEnty = new VTOOrderEntity()
          vtoOrderEnty.setHeaderDataEntity(headerEnty)
          vtoOrderEnty.setLineDataEntity(asJavaList(lineEntyList.toList));
          listOfVTOOrders += (vtoOrderEnty);
          lineEntyList.clear()
        }
      }

      if (!resend) { // in case of resend of all orders , status updates and exports are not needed
        statusUpdateForDSD(articleEntityList, con)
        updateBestxd_id4Resend(articleEntityList, updateDSDResendStatus, con, true)
        val dsdOrdersMap = articleEntityList.filter(ele => ele.ordType == RootAppConstants.DSD_TYP && ele.bestell_xd_id !=3)
          .groupBy(ele => (ele.puar, ele.supplierNo, ele.dsdHierLfd, ele.orderDate, ele.deliveryDate))
        dsdOrdersMap.foreach(ele => {
          exportControl(0, slHierarchyNr.toInt, ele._1._1, ele._1._2, 0, ele._1._4, ele._1._5, 6, ele._1._3, con)
        })
      } // resend if end

    } catch {
      case sqlE: SQLException => log.error("setDSDOrders() operation is  failed:", sqlE)
      case e: Exception       => log.error("setDSDOrders() operation is failed:", e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    listOfVTOOrders
  }

  /**
   * add STOC orders in the same list having BBXD, RUSH And DSD orders
   * each order having both header and lines data
   * add all update orders to same list
   * reset the WWS status to original for the orders
   * insertion/update record in ZB_t_export_steuerung_xd for stoc type
   *  update bestellung_xd_id from 1 to 2 in the transaction tables for updated orders
   */

  def getStockOrders(supplierNo: Int, hoGln: String, listOfVTOOrders: ListBuffer[VTOOrderEntity],
                     artMd: HashMap[ArtVarGeb, ArticleInfoEntity], con: Connection,ord:Long= -1) = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var previousOrderNo = 0L
    var headerEnty: VTOOrderHeaderEntity = null
    val lineEntyList = ListBuffer[VTOOrderLineEntity]()
    val articleEntityList = ListBuffer[VTOArticleEntity]()
    try {
      pStmt = if(!resend)con.prepareStatement(qryForStockOrders) else con.prepareStatement(resendStocOrdsQry(ord))
      pStmt.setInt(1, supplierNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val projectId = rs.getLong("projectId")
        val puar = rs.getInt("eksg")
        val ordType = rs.getString("ordType")
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val gebiNr = rs.getInt("gebiNr")
        val orderDay = rs.getDate("orderDate")
        val deliveryDate = rs.getDate("deliveryDate")
        val orderNo = rs.getLong("orderNo")
        val dcNr = rs.getInt("dcNr")
        val tid = rs.getLong("tid")
        val actualQty = rs.getBigDecimal("orderQty")
        val buyingPriceEuro = rs.getBigDecimal("price")
        val mrp = rs.getBigDecimal("mrp")
        val vat = rs.getBigDecimal("vat")
        val cot = rs.getInt("cot")
        val supplierNo = rs.getInt("supplier")
        val subSysNo = rs.getInt("subsys_art_nr")
        val status = 0
        val bestellung_xd_id =(if(!resend) rs.getInt("bestellung_xd_id") else 0)
        val artId = ArtVarGeb(artNr, varNr, gebiNr)
        val (sortText, grossenText, artDesc) = artMd.get(artId) match {
          case Some(x) => (x.sortText, x.sizeText, x.articleDescription)
          case None    => ("", "", "")
        }
         val newDeliveryDc = getDeliverDayDc(dcNr,supplierNo)
        val iln_warenempfaenger = getiln_warenempfaengerNumber(con, if(newDeliveryDc != 0)newDeliveryDc else dcNr, deliveryDate)
        if (previousOrderNo != orderNo) {
          if (lineEntyList != null && !lineEntyList.isEmpty) {
            val vtoOrderEnty = new VTOOrderEntity()
            vtoOrderEnty.setHeaderDataEntity(headerEnty)
            vtoOrderEnty.setLineDataEntity(asJavaList(lineEntyList.toList));
            listOfVTOOrders += (vtoOrderEnty);
            lineEntyList.clear()
          }
          val EdiKzNdiln_warenlieferant = getEdiKzNdiln_warenlieferant(con, supplierNo, deliveryDate)
          val iln_warenlieferant = EdiKzNdiln_warenlieferant._2
          headerEnty = getExportProducerHeader(iln_warenlieferant, iln_warenempfaenger, null, supplierNo,
            orderNo, deliveryDate, hoGln, 0, false, false, con)
          previousOrderNo = orderNo
        }

        val priceType = getPriceType(puar, con)

        val lineEnty = getOrderLineData(iln_warenempfaenger, artNr, varNr, gebiNr, orderNo, supplierNo, dcNr, slHierarchyNr,
          actualQty, buyingPriceEuro, mrp, vat, orderDay, deliveryDate, ordType, priceType, subSysNo, if(null==sortText) "" else sortText, if(null==grossenText) "" else grossenText, artDesc, con)
        lineEntyList += (lineEnty)

        val vtoArtEnty = VTOArticleEntity(projectId, puar, orderNo, ordType, cot, artNr, varNr, gebiNr, tid, 0L, supplierNo,
          dcNr, status, 0, orderDay, deliveryDate, "", bestellung_xd_id)
        articleEntityList += (vtoArtEnty)
      }
      if (rs.isAfterLast()) {
        if (lineEntyList != null && !lineEntyList.isEmpty) {
          val vtoOrderEnty = new VTOOrderEntity()
          vtoOrderEnty.setHeaderDataEntity(headerEnty)
          vtoOrderEnty.setLineDataEntity(asJavaList(lineEntyList.toList));
          listOfVTOOrders += (vtoOrderEnty);
          lineEntyList.clear()
        }
      }

      

      if (!resend) { // in case of resend of all orders , status updates and exports are not needed
        val updateSTOCOrdersArtListEnty = getAllUpdateOrdersForSTOC(listOfVTOOrders, hoGln, supplierNo, artMd, con)
        statusUpdateForStock(articleEntityList, con)
        updateBestxd_id4Resend(articleEntityList, updateHeadStatus, con)
        updateHeaderStatusForBBXDRUSHAndSTOC(updateSTOCOrdersArtListEnty, con)
        updateStatusForSTOCOrders(updateSTOCOrdersArtListEnty, con)
        
        val stocOrdersMap = articleEntityList.filter(ele => ele.ordType == RootAppConstants.STOC_TYP && ele.bestell_xd_id !=3)
          .groupBy(ele => (ele.puar, ele.supplierNo, ele.dcNo, ele.orderDate, ele.deliveryDate))
        stocOrdersMap.foreach(ele => {
          exportControl(0, slHierarchyNr.toInt, ele._1._1, ele._1._2, ele._1._3, ele._1._4, ele._1._5, 3, 0, con)
        })

        val updateSTOCOrdersMap = updateSTOCOrdersArtListEnty.filter(ele => ele.ordType == RootAppConstants.STOC_TYP)
          .groupBy(ele => (ele.puar, ele.supplierNo, ele.dcNo, ele.orderDate, ele.deliveryDate))
        updateSTOCOrdersMap.foreach(ele => {
          exportControl(0, slHierarchyNr.toInt, ele._1._1, ele._1._2, ele._1._3, ele._1._4, ele._1._5, 3, 0, con)
        })

      } //resend clause if end
    } catch {
      case sqlE: SQLException => log.error("setStockOrders() operation is  failed:", sqlE)
      case e: Exception       => log.error("setStockOrders() operation is failed:", e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    listOfVTOOrders
  }

  def getExportProducerHeader(iln_warenlieferant: String, iln_warenempfaenger: String, iln_store: String,
                              supplierNo: Int, orderNo: Long, deliveryDate: Date, glnInvoice: String, stHierNo: Int,
                              isPaxd: Boolean = false, isDSD: Boolean = false, con: Connection): VTOOrderHeaderEntity = {
    var specialText: String = ""
    var specialTextEng: String = ""
    val country = RootApp.countryBasedOnDB
    var supplierType: Int = 0
    val isForeignSupplier = checkIsFoerignSupplier(supplierNo, con)
    country match {
      case "IN" => {
        supplierType = new MRPUtils().getImportSl(supplierNo, stHierNo, con)
        supplierType match {
          case 1 => //Special Text information is not need for local supplier 
          case _ => specialText = if (RootApp.specialText == "N") "" else RootApp.specialText
        }
      }
      case _ =>
        specialText = if (RootApp.specialText == "N") "" else RootApp.specialText
        specialTextEng = if (RootApp.specialTextEng == "N") "" else RootApp.specialTextEng
    }
    var gln_supplier = iln_warenlieferant
    var gln_buyer = iln_warenempfaenger
    var gln_delivery_party = iln_warenempfaenger
    var gln_invoice = iln_warenempfaenger
    var dist_Gln: String = ""
    if (RootApp.isDIST_GLN_DEFAULT.nonEmpty && !RootApp.isDIST_GLN_DEFAULT.equals("0")) dist_Gln = RootApp.isDIST_GLN_DEFAULT
    else {
      RootApp.isDIST_GLN_STEERING match {
        case "1" => dist_Gln = getDist_Gln(con, supplierNo, deliveryDate)
        case "0" => dist_Gln = "0"
      }
    }

    if (glnInvoice != null) {
      gln_invoice = glnInvoice
    }

    //PAXD
    if (isPaxd && iln_store == null) {
      gln_buyer = "0"
    } else if (isPaxd && iln_store != null) {
      gln_buyer = iln_store
    } else if (isDSD && iln_store != null) {
      gln_delivery_party = iln_store
      gln_buyer = iln_store
    }

    val text = RootApp.isEDINewStructureReq match {
      case true =>
        if (isForeignSupplier == false && specialText != null) specialText
        else if (isForeignSupplier == true && specialTextEng != null) specialTextEng
        else ""
      case false => ""
    }

    if (RootApp.ilnStore != null && !RootApp.ilnStore.equalsIgnoreCase("-1")) gln_buyer = RootApp.ilnStore.toString()
    val date = DateUtil.utilDateToSqlTimestamp(new Date()).toString()
    val glnSupplier = toLong(gln_supplier).getOrElse(0L)
    val glnBuyer = toLong(gln_buyer).getOrElse(0L)
    val glnDeliveryPart = toLong(gln_delivery_party).getOrElse(0L)
    val invoiceGLN = toLong(gln_invoice).getOrElse(0L)
    val distGLN = toLong(dist_Gln).getOrElse(0L)
    new VTOOrderHeaderEntity(glnSupplier, glnBuyer, glnDeliveryPart, invoiceGLN, distGLN, orderNo,
      supplierNo, date, deliveryDate.toString(), text)
  }

  /**Check for the given supplier and Print the comment in English or in local language*/
  def checkIsFoerignSupplier(suppNo: Long, con: Connection) = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var suppLang: String = null
    var exceptionLangList = List("")
    var isForeignSupplier = false
    val exceptionlist = RootApp.exceptionLang
    try {
      pStmt = con.prepareStatement(forigenSuppCheckQry)
      log.debug("checkIsFoerignSupplier" + forigenSuppCheckQry)
      pStmt.setLong(1, suppNo)
      rs = pStmt.executeQuery()
      if (rs.next()) suppLang = rs.getString("lang")
      exceptionLangList = exceptionlist.split(",").toList
      if (suppLang != null) {
        if (exceptionLangList.contains(suppLang.toUpperCase())) isForeignSupplier = false
        else isForeignSupplier = true
      } else isForeignSupplier = true
    } catch {
      case sqlE: SQLException => log.error("checkIsFoerignSupplier is failed:", sqlE)
      case e: Throwable       => log.error("checkIsFoerignSupplier is failed:", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    isForeignSupplier
  }

  /**To get distGln value */
  def getDist_Gln(con: Connection, supplierNumber: Int, deliveryDate: Date) = {
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var suppDistGln = "0"
    try {
      pstmt = con.prepareStatement(distGlnQuery)
      pstmt.setDate(1, DateUtil.toSqlDate(deliveryDate)) // valid from
      pstmt.setInt(2, supplierNumber)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        suppDistGln = rs.getString("DIST_GLN")
      }
    } catch {
      case e: Exception => log.error("EDI Headerdata: Error getting Dist_Gln number for supplier")
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
    suppDistGln
  }

  /**To get EdiKz and iln_warenlieferant values */
  def getEdiKzNdiln_warenlieferant(con: Connection, supplierNumber: Int, deliveryDate: Date) = {
    var iln_warenlieferant = ""
    var ediKZ: Long = 0
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      pstmt = con.prepareStatement(supplierEdiInfoQuery)
      pstmt.setInt(1, supplierNumber) // VLUserId
      pstmt.setDate(2, DateUtil.toSqlDate(deliveryDate)) // valid from
      pstmt.setDate(3, DateUtil.toSqlDate(deliveryDate)) // valid from
      pstmt.setDate(4, DateUtil.toSqlDate(deliveryDate)) // valid from
      rs = pstmt.executeQuery()
      var supInfoList = ListBuffer[String]()
      while (rs.next()) {
        supInfoList.+=(rs.getString("iln_nr") + "," + rs.getInt("edi_kz"))
      }

      if (supInfoList.size > 0) {
        var supInfo = supInfoList(0).split(",")
        iln_warenlieferant = supInfo(0)
        ediKZ = supInfo(1).toLong
      }
    } catch {
      case e: Exception => log.error("EDI Headerdata: Error getting ILN number for supplier")
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
    (ediKZ, iln_warenlieferant)
  } // end of getEdiKzNdiln_warenlieferant

  def getiln_warenempfaengerNumber(con: Connection, supplierNumberDC: Int, deliveryDate: Date) = {
    var iln_warenempfaenger = new String()
    try {
      // Informations of distribution centers
      var pstmt: PreparedStatement = null
      pstmt = con.prepareStatement(DCInfoQuery)
      pstmt.setInt(1, supplierNumberDC) // VLUserId
      pstmt.setDate(2, DateUtil.toSqlDate(deliveryDate)) // valid from
      pstmt.setDate(3, DateUtil.toSqlDate(deliveryDate)) // valid from
      pstmt.setDate(4, DateUtil.toSqlDate(deliveryDate)) // valid from
      var rs = pstmt.executeQuery()
      var DCInfoList = ListBuffer[String]()
      while (rs.next()) {
        DCInfoList.+=(rs.getString("iln_nr"))
      }

      if (DCInfoList.size > 0) {
        iln_warenempfaenger = DCInfoList(0)
      }
    } catch {
      case e: Exception => log.error("EDI Headerdata: Error getting ILN number for DC")
    }
    iln_warenempfaenger
  } // end of getiln_warenempfaengerNumber
  
   /* Getting New Deliveryday Dc instead order DC */ 
  def getDeliverDayDc(dcNum:Int, suppNo:Int):Int = {
      val con = RootApp.datasource.getConnection() 
      var pStmt: PreparedStatement = null
      var rs: ResultSet = null
      var deldayDC= 0
    try { 
       pStmt = con.prepareStatement("SELECT OD.ORD_DC, OD.ORD_DC_NAME, OD.DEL_DC, OD.DEL_DC_NAME, OD.COMM_SUPP, OD.COMM_SUPP_NAME FROM ZB_ORDER_DELIVERY_DC_SUPP OD where 1=1 AND  OD.ORD_DC =?  AND  OD.COMM_SUPP = ? " )
      pStmt.setInt(1, dcNum)
      pStmt.setInt(2, suppNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
       deldayDC = rs.getInt("DEL_DC")
      } //end of while     
    } catch {
      case sqlE: Exception => {
        log.error("Searching  Deliveryday DC for VTO  record  is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Searching  Deliveryday DC for VTO  record is failed:" ,e)
        throw e
      }
      
    }
    finally {
      if (con != null) con.close()
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()      
    }
  deldayDC
  }

  /**Get HO GLN number*/
  def getHoGln(con: Connection): String = {
    var nHoGln = ""
    var rs: java.sql.ResultSet = null
    log.debug("hierLfdVonQry :" + hierLfdVonQry)
    val pStmt = con.prepareStatement(hierLfdVonQry)
    try {
      val refdate = DateUtil.getCutOffDate()
      log.info("hierLfdVon generated from C02_parameters" + RootApp.hierLfdVon)
      pStmt.setString(1, RootApp.hierLfdVon)
      pStmt.setDate(2, DateUtil.toSqlDate(refdate))
      rs = pStmt.executeQuery()
      while (rs.next()) nHoGln = rs.getString("nHoGln")
    } catch {
      case e: Exception => log.error("Error retrieving HO GLN" + hierLfdVonQry);
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    nHoGln
  } //end of getHoGln 

  def calLeadtimeCorrDelDateForDC(dcNum: Int, delDay: Date, con: Connection): Date = {
    var stmt: CallableStatement = null
    val date = new java.util.Date()
    var delDate: Date = null
    /** Get the In Memory Article Information */
    try {
      log.debug("Start exportPredOrders ...")
      stmt = con.prepareCall("{? = call zb020k01.GET_DC_DEL_DATE(?,trunc(?),trunc(?))}")
      log.debug(" calLeadtimeCorrDelDateForDC: function  call zb020k01.GET_DC_DEL_DATE(?,?,?) ")
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.DATE)
      //set Input parameters
      stmt.setInt(2, dcNum)
      stmt.setDate(3, DateUtil.toSqlDate(date))
      stmt.setDate(4, DateUtil.toSqlDate(delDay))
      // Execute the procedure call 
      stmt.execute()
      delDate = stmt.getDate(1)
    } catch {
      case sqlE: SQLException => log.error("calLeadtimeCorrDelDateForDC() operation is  failed:", sqlE)
      case e: Exception       => log.error("calLeadtimeCorrDelDateForDC() operation is  failed:", e)
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
    delDate
  } //end of calLeadtimeCorrDelDateForDC

  /**To get the PAXD supplier list */
  def getPaxdSupplierList(con: Connection): ListBuffer[Long] = {
    var rs: java.sql.ResultSet = null
    val paxdSupLb = ListBuffer[Long]()
    try {
      val pStmt = con.prepareStatement("select lifno.LIEF_NR as suppNo from ZB_T_PAXD_LIEFERANTEN_XD lifno")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        paxdSupLb.+=(rs.getLong("suppNo"))
      } //end of while  
    } catch {
      case sqlE: SQLException => log.error(" getPaxdSupplierList()  failed:", sqlE)
      case e: Exception       => log.error(" getPaxdSupplierList()  failed:", e)
    } finally {
      if (rs != null) rs.close()
    } //end of finally
    paxdSupLb
  } //end of getPaxdSupplierList

  def getBbxdDsdProjList(con: Connection): ListBuffer[Long] = {
    var rs: java.sql.ResultSet = null
    val pidLi = ListBuffer[Long]()
    try {
      val pStmt = con.prepareStatement(getBbxdDsdProjs)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        pidLi.+=(rs.getLong("PROJEKT_XD_ID"))
      } //end of while  
    } catch {
      case sqlE: SQLException => log.error(" getBbxdDsdProjList()  failed:", sqlE)
      case e: Exception       => log.error(" getBbxdDsdProjList()  failed:", e)
    } finally {
      if (rs != null) rs.close()
    } //end of finally
    pidLi
  } 
  
  def getEanAndEanKZNumbers(articleNo: Int, varientNo: Int, bundleNo: Int,
                            supplierNo: Int, deliveryDate: Date, con: Connection): (String, String) = {
    var ean = "0"
    var eanKZ = "0"
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var sqlQuery = ListBuffer[String]()
    try {
      log.debug("eanQry :" + eanQry)
      pStmt = con.prepareStatement(eanQry)
      pStmt.setInt(1, articleNo)
      pStmt.setInt(2, varientNo)
      pStmt.setInt(3, bundleNo)
      pStmt.setInt(4, supplierNo)
      pStmt.setDate(5, DateUtil.toSqlDate(deliveryDate))
      rs = pStmt.executeQuery()
      while (rs.next()) {
        sqlQuery.+=(rs.getString("ean"))
      } //end of while
      if (sqlQuery.size > 0) ean = sqlQuery.head
      if (ean.length() > 13) {
        eanKZ = ean.substring(0, 1)
        ean = ean.substring(1, 14)
      }
    } catch {
      case sqlE: SQLException => log.error(" getEanAndEanKZNumbers() failed:", sqlE)
      case e: Exception       => log.error(" getEanAndEanKZNumbers() failed:", e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()

    }
    (ean, eanKZ)
  }

  def getArtNrLief(articleNo: Int, varientNo: Int, bundleNo: Int,
                   supplierNo: Int, deliveryDate: Date, con: Connection): String = {
    var artNrLief = "0"
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var artSuplrList = ListBuffer[String]()
    try {
      log.debug("artSuplrQry :" + artSuplrQry)
      pStmt = con.prepareStatement(artSuplrQry)
      pStmt.setInt(1, articleNo)
      pStmt.setInt(2, varientNo)
      pStmt.setInt(3, bundleNo)
      pStmt.setInt(4, supplierNo)
      pStmt.setDate(5, DateUtil.toSqlDate(deliveryDate))
      rs = pStmt.executeQuery()
      while (rs.next()) {
        artSuplrList.+=(rs.getString(1))
      }
      if (artSuplrList.size > 0) artNrLief = artSuplrList.head
    } catch {
      case sqlE: SQLException => log.error(" getArtNrLief() failed:", sqlE)
      case e: Exception       => log.error(" getArtNrLifailed:", e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    artNrLief
  }


  def getVerpArtDetails(articleNo: Int, bundleNo: Int, supplierNo: Int,
                        deliveryDate: Date, con: Connection): String = {
    var verp_art = ""
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      log.debug("uc4artQry: " + uc4artQry)
      pStmt = con.prepareStatement(uc4artQry)
      pStmt.setInt(1, articleNo)
      pStmt.setInt(2, bundleNo)
      pStmt.setDate(3, DateUtil.toSqlDate(deliveryDate))
      rs = pStmt.executeQuery()
      var verpArtList = new ListBuffer[String]()
      while (rs.next()) {
        verpArtList.+=(rs.getString("uc4_verp_art"))
      } //end of while
      if (verpArtList.size > 0 && verpArtList.head != null) verp_art = verpArtList.head.toString()
    } catch {
      case sqlE: SQLException => log.error(" getVerpArtDetails() failed:", sqlE)
      case e: Exception       => log.error(" getVerpArtDetails() failed:", e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    verp_art
  }


  /**
   * set supplier  MOQ and FACTOR for each  article
   */
  def findMOQMultipleForArticleSuppliers(artNr: Int, varNr: Int, gebiNr: Int,
                                         supNo: Int, con: Connection): (BigDecimal, Boolean) = {
    var suppFactor = false
    val pStmt = con.prepareStatement(artSuppMOQFactorQuery)
    var rs: ResultSet = null
    var moq = new BigDecimal(1)
    try {
      log.debug("artSuppMOQFactorQuery:" + artSuppMOQFactorQuery)
      /** set the input values */
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, varNr)
      pStmt.setInt(3, gebiNr)
      pStmt.setInt(4, supNo)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        moq = if (rs.getBigDecimal("moq") != null && rs.getBigDecimal("moq") != 0) rs.getBigDecimal("moq") else moq
        suppFactor = if (rs.getInt("isMultiple") == 0) false else true
      } //end of while  
    } catch {
      case sqlE: SQLException => log.error("findMOQMultipleForArticleSuppliers()  failed:", sqlE)
      case e: Exception       => log.error("findMOQMultipleForArticleSuppliers()  failed:", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    (moq, suppFactor)
  } // end of setSuppMOQAndFactor

  def getOrderLineData(iln_warenempfaenger: String, articleNo: Int, varientNo: Int,
                       bundleNo: Int, orderNo: Long, supplierNo: Int, dcNumber: Int, slHierarchyNr: BigInteger,
                       orderQty: BigDecimal, price: BigDecimal, mrp: BigDecimal, vat: BigDecimal, ordDate: Date,
                       deliveryDate: Date, ordType: String, priceType: String, subSysNo: Int, sortText: String,
                       sizeText: String, artDesc: String, con: Connection) = {

    val eanAndEanKZ = getEanAndEanKZNumbers(articleNo, varientNo, bundleNo, supplierNo, deliveryDate, con)

    val artNrLief = getArtNrLief(articleNo, varientNo, bundleNo, supplierNo, deliveryDate, con)

    val verpArtdetails = getVerpArtDetails(articleNo, bundleNo, supplierNo, deliveryDate, con)

    val deatilsOfMOQ = findMOQMultipleForArticleSuppliers(articleNo, varientNo, bundleNo, supplierNo, con)

    var buyingPrEuro = scala.math.BigDecimal(0)
    var _mrp = scala.math.BigDecimal(0)
    var nbpSuppliers = ListBuffer[JBigInteger]()

    val buyingPriceEuro = if ((ordType == RootAppConstants.DSD_TYP) || (price != null && price != BigDecimal.ZERO)) price
    else getArtBuyingPrice(articleNo, varientNo, bundleNo, supplierNo, dcNumber, ordDate, deliveryDate, 0, ordType, priceType, con)

    if (buyingPriceEuro != null) {
      nbpSuppliers.+=(JBigInteger.valueOf(supplierNo.toLong))
      if (actualParamConfig.priceOnOrders) {
        try {
          var nbpOnOrders = findNBPOnOrdersForSuppliers(nbpSuppliers, slHierarchyNr, ordDate, con)
          val druke_reke = if (nbpOnOrders.get(supplierNo.toInt) != None) nbpOnOrders.get(supplierNo.toInt).get else 0
          if (druke_reke == 1 || druke_reke == 2) buyingPrEuro = scala.math.BigDecimal(buyingPriceEuro).setScale(4, scala.math.BigDecimal.RoundingMode.HALF_DOWN)
          if (druke_reke == 2 || druke_reke == 3) _mrp = scala.math.BigDecimal(mrp).setScale(4, scala.math.BigDecimal.RoundingMode.HALF_DOWN)
        } catch {
          case e: Exception => log.error("Error getting price on orders information", e)
        }
      }
    } else buyingPrEuro = JBigDecimal.valueOf(0)

    val buyingUnit: BigDecimal = {
      
      var result: BigDecimal = null
      if (orderQty != null && deatilsOfMOQ._1 != null && deatilsOfMOQ._1 != new BigDecimal(0)) {
        try {
          result = orderQty.divide(deatilsOfMOQ._1)
        } catch {
          case e: ArithmeticException => log.error("getBuyingUnitQuantityByDCMOQ", e); result = orderQty.divide(deatilsOfMOQ._1, BigDecimal.ROUND_UP)
        }
      }
      result
    }

    val glnBuyer = toLong(iln_warenempfaenger).getOrElse(0L)
    val ean = toLong(eanAndEanKZ._1).getOrElse(0L)
    val eanKZ = toInt(eanAndEanKZ._2).getOrElse(0)
    val artNoLief = toInt(artNrLief).getOrElse(0)
    val orderFactor = toInt(deatilsOfMOQ._1.toString).getOrElse(0)

    val roundedQuantity = scala.math.BigDecimal(orderQty).setScale(2, scala.math.BigDecimal.RoundingMode.HALF_DOWN)

    var orderFact = scala.math.BigDecimal(0)
    var roundedBuyingUnit = scala.math.BigDecimal(0)
    var _vat = scala.math.BigDecimal(0)
    var multiple = ""

    RootApp.isEDINewStructureReq match {
      case true => {
        orderFact = scala.math.BigDecimal(deatilsOfMOQ._1).setScale(1, scala.math.BigDecimal.RoundingMode.HALF_DOWN)
        multiple = if (deatilsOfMOQ._2) "1" else "0"
        if (buyingUnit != null) {
          roundedBuyingUnit = scala.math.BigDecimal(buyingUnit).setScale(2, scala.math.BigDecimal.RoundingMode.HALF_DOWN)
        }
        if (mrp != null) _mrp = mrp
        if (vat != null) _vat = vat
      }
      case false =>
    }

    new VTOOrderLineEntity(glnBuyer, orderNo, ean, eanKZ, artNoLief, subSysNo, roundedQuantity.bigDecimal, verpArtdetails,
      articleNo, varientNo, bundleNo, artDesc, sortText, sizeText, buyingPrEuro.bigDecimal, orderFact.bigDecimal,
      multiple, roundedBuyingUnit.bigDecimal, _mrp.bigDecimal, _vat.bigDecimal)
  }

  def getStoreILN(storeNumber: Integer, con: Connection): JBigInteger = {
    val pStmt = con.prepareStatement(storeILNNrQuery)
    log.debug("storeILNNrQuery :" + storeILNNrQuery)
    var rs: ResultSet = null
    var strILNNr: JBigInteger = null
    try {
      val refdate = new Date()
      pStmt.setInt(1, storeNumber)
      pStmt.setDate(2, DateUtil.toSqlDate(refdate))
      rs = pStmt.executeQuery()
      while (rs.next()) {
        strILNNr = if (rs.getString(1) != null) JBigInteger.valueOf(rs.getString(1).toLong) else JBigInteger.valueOf(0)
      }
    } catch {
      case e: Exception => { log.error("Error retrieving while getStoreILN", e) }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    strILNNr
  }

   def statusUpdate4BBXDRush(vtoArticleEntyList: ListBuffer[VTOArticleEntity], con: Connection) {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(qryForUpdateStatusOFBBXDRush)
      log.debug("qryForUpdateStatusOFBBXDRush: " + qryForUpdateStatusOFBBXDRush)
      vtoArticleEntyList.filterNot(_.bestell_xd_id == 3)
      .groupBy(ele => (ele.articleNo, ele.varientNo, ele.bundleNo, ele.tid))
        .foreach(ele => {
          pStmt.setString(1, RootAppConstants.STATUS_EPR)
          pStmt.setString(2, RootAppConstants.STATUS_EPR)
          pStmt.setInt(3, ele._1._1)
          pStmt.setInt(4, ele._1._2)
          pStmt.setInt(5, ele._1._3)
          pStmt.setLong(6, ele._1._4)
//          pStmt.setLong(6, ele._1._5)
          pStmt.addBatch()
        })
      pStmt.executeBatch()
    } catch {
      case sqlE: SQLException => log.error(" statusUpdate4BBXDRush() failed:", sqlE); throw sqlE
      case e: Exception       => log.error("statusUpdate4BBXDRush failed:", e); throw e
    } finally {
      if (pStmt != null) pStmt.close()
    }
  }
   
  def statusUpdateForDSD(vtoArticleEntyList: ListBuffer[VTOArticleEntity], con: Connection) {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(qryForUpdateStatusDSDOrders)
      log.debug("qryForUpdateStatusDSDOrders :" + qryForUpdateStatusDSDOrders)
      vtoArticleEntyList.filterNot(_.bestell_xd_id == 3)
      .groupBy(ele => (ele.articleNo, ele.varientNo, ele.bundleNo, ele.tid))
        .foreach(ele => {
          pStmt.setString(1, null)
          pStmt.setInt(2, ele._1._1)
          pStmt.setInt(3, ele._1._2)
          pStmt.setInt(4, ele._1._3)
          pStmt.setLong(5, ele._1._4)
          pStmt.addBatch()
        })
      pStmt.executeBatch()
    } catch {
      case sqlE: SQLException => log.error(" statusUpdateForDSD() failed:", sqlE); throw sqlE
      case e: Exception       => log.error(" statusUpdateForDSD failed:", e); throw e
    } finally {
      if (pStmt != null) pStmt.close()
    }
  }
   def statusUpdateForStock(vtoArticleEntyList: ListBuffer[VTOArticleEntity], con: Connection) {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(qryForUpdateStatusSTOCOrders)
      log.debug("qryForUpdateStatusSTOCOrders :" + qryForUpdateStatusSTOCOrders)
      vtoArticleEntyList.filterNot(_.bestell_xd_id==3)
      .groupBy(ele => (ele.articleNo, ele.varientNo, ele.bundleNo, ele.tid))
        .foreach(ele => {
          pStmt.setString(1, null)
          pStmt.setInt(2, ele._1._1)
          pStmt.setInt(3, ele._1._2)
          pStmt.setInt(4, ele._1._3)
          pStmt.setLong(5, ele._1._4)
          pStmt.addBatch()
        })
      pStmt.executeBatch()
    } catch {
      case sqlE: SQLException => log.error(" statusUpdateForStock() failed:", sqlE); throw sqlE
      case e: Exception       => log.error(" statusUpdateForStock failed:", e); throw e
    } finally {
      if (pStmt != null) pStmt.close()
    }
  }

def exportControl(projectId: Long, slHierarchyNumber: Int, puar: Int, supNo: Long, dcNo: Int,
                    ordDate: Date, delDate: Date, exportType: Int, dsdStHierLfd: Int, con: Connection) {
    var pStmtSelect: PreparedStatement = null
    var pStmtInsert: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var addExport = true
    val isPastDate = DateUtil.isPastDate(ordDate)
    val param = if (exportType >= 7 || exportType == 3 || exportType == 6) new String(" AND status = 1 ") else new String("")
    val mark_hier_lfd = if (dsdStHierLfd != 0) s" And markt_hier_lfd =${dsdStHierLfd}" else ""
    val exportControlQuery = getExpContronId + param + mark_hier_lfd
    val hier_lfd = if (dsdStHierLfd != 0) dsdStHierLfd else null
    try {
      log.debug("ExportControl" + exportControlQuery)
      pStmtSelect = con.prepareStatement(exportControlQuery)
      pStmtSelect.setDate(1, if (isPastDate) DateUtil.getCurrentDate() else DateUtil.toSqlDate(delDate))
      pStmtSelect.setDate(2, if (isPastDate) DateUtil.getCurrentDate() else DateUtil.toSqlDate(ordDate))
      pStmtSelect.setInt(3, exportType)
      pStmtSelect.setInt(4, 0)
      pStmtSelect.setInt(5, slHierarchyNumber)
      pStmtSelect.setLong(6, projectId)
      pStmtSelect.setInt(7, puar)
      pStmtSelect.setLong(8, supNo)
      pStmtSelect.setInt(9, dcNo)
      rs = pStmtSelect.executeQuery()
      while (rs.next()) {
        if (rs.getObject("ecId") != 0 && addExport) {
          addExport = false
        }
      }
      if (addExport) {
        pStmtInsert = con.prepareStatement(insertExportQuery)
        log.debug("ExportControl" + insertExportQuery)
        pStmtInsert.setDate(1, if (isPastDate) DateUtil.getCurrentDate() else DateUtil.toSqlDate(ordDate))
        pStmtInsert.setDate(2, if (isPastDate) DateUtil.getCurrentDate() else DateUtil.toSqlDate(delDate))
        pStmtInsert.setInt(3, RootAppConstants.EXPORTCONTROL_STATUS_PREPARED.intValue())
        pStmtInsert.setInt(4, 0)
        pStmtInsert.setObject(5, hier_lfd)
        pStmtInsert.setInt(6, puar)
        pStmtInsert.setInt(7, exportType)
        pStmtInsert.setInt(8, dcNo)
        pStmtInsert.setLong(9, supNo)
        pStmtInsert.setLong(10, projectId)
        pStmtInsert.setInt(11, slHierarchyNumber)
        pStmtInsert.setString(12, "WS_UPDATE")
        pStmtInsert.setString(13, "WS_UPDATE")
        pStmtInsert.executeUpdate()
      }
      val message = s"orders sent via service call- projecktId:${projectId}, orderDate:${ordDate}, deliveryDate:${delDate}, exportType:${exportType}, puar:${puar}, supplierNo:${supNo}, dcNo:${dcNo}"
      writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_WS_EXPORT, message,
        RootAppConstants.PRIORITY_INFO, null, con)
    } catch {
      case sql: SQLException => {
        log.error("ExportControl operation failed...")
        val message = s"failed sending orders via service call- projecktId:${projectId}, orderDate:${ordDate}, deliveryDate:${delDate}, exportType:${exportType}, puar:${puar}, supplierNo:${supNo}, dcNo:${dcNo}"
        writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, message, RootAppConstants.PRIORITY_ERROR, sql.toString(), con)
         throw sql
      }
      case e: Exception => {
        log.error("ExportControl operation failed...")
        val message = s"failed sending orders via service call- projecktId:${projectId}, orderDate:${ordDate}, deliveryDate:${delDate}, exportType:${exportType}, puar:${puar}, supplierNo:${supNo}, dcNo:${dcNo}"
        writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, message, RootAppConstants.PRIORITY_ERROR, e.toString(), con)
        throw e
      }
    } finally {
      if (pStmtSelect != null) pStmtSelect.close()
      if (pStmtInsert != null) pStmtInsert.close()
      if (rs != null) rs.close()
    }
  } // end of export control

  def exportControlForBBXD(projId: Long, exportType: Int, expNr: Int, ordDate: Date, deliveryDate: Date,
                           cycle: Int, isBBXDSupplier: Boolean, con: Connection) = {
    var pStmtSelect: PreparedStatement = null
    var pStmtInsert: PreparedStatement = null
    var pStmtUpd: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var addExport = true
    var isUpdateReq = false
    var executionId = 0
    val isPastDate = DateUtil.isPastDate(ordDate)
    val param = if (exportType >= 7 && exportType != 20) new String(" AND status = 1 ") else new String("")
    val exportControlQuery = getExpControlId(expNr) + param
    try {
      log.debug("ExportControl" + exportControlQuery)
      pStmtSelect = con.prepareStatement(exportControlQuery)
      pStmtSelect.setDate(1, if (isPastDate) DateUtil.getCurrentDate() else DateUtil.toSqlDate(deliveryDate))
      pStmtSelect.setDate(2, if (isPastDate) DateUtil.getCurrentDate() else DateUtil.toSqlDate(ordDate))
      pStmtSelect.setInt(3, exportType)
      pStmtSelect.setInt(4, cycle)
      pStmtSelect.setInt(5, RootApp.vl_HierLfd)
      pStmtSelect.setLong(6, projId)
      rs = pStmtSelect.executeQuery()
      while (rs.next()) {
        executionId = rs.getInt("ecId")
        if (executionId != 0 && addExport) {
          addExport = false
          val status = rs.getInt("status")
          if (status == 3 || status == 4 || status == 6 || status == 0) isUpdateReq = true
        }
      }
      if (addExport) {

        pStmtInsert = con.prepareStatement(insertExportSterungQuery)
        log.debug("ExportControl" + insertExportSterungQuery)
        var expStatus = 1

        if (isBBXDSupplier) expStatus = RootAppConstants.EXPORTCONTROL_STATUS_PREPARED
        else if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue()) expStatus = RootAppConstants.EXPORTCONTROL_STATUS_WAITING

        pStmtInsert.setDate(1, if (isPastDate) DateUtil.getCurrentDate() else DateUtil.toSqlDate(ordDate))
        pStmtInsert.setDate(2, if (isPastDate) DateUtil.getCurrentDate() else DateUtil.toSqlDate(deliveryDate))
        pStmtInsert.setInt(3, expStatus)
        pStmtInsert.setInt(4, cycle)
        pStmtInsert.setInt(5, exportType)
        pStmtInsert.setLong(6, projId)
        pStmtInsert.setInt(7, RootApp.vl_HierLfd)
        pStmtInsert.setString(8, "WS_UPDATE")
        pStmtInsert.setString(9, "WS_UPDATE")

        (expNr != 0) match {
          case true => pStmtInsert.setInt(10, expNr.toInt)
          case _    => pStmtInsert.setNull(10, Types.INTEGER)
        }
        pStmtInsert.executeUpdate()
      } else if (!addExport && isUpdateReq) {
        var expStatus = 1
        if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue()) expStatus = RootAppConstants.EXPORTCONTROL_STATUS_WAITING
        log.debug("updateExpControlId" + updateExpControlId)
        pStmtUpd = con.prepareStatement(updateExpControlId)
        pStmtUpd.setInt(1, expStatus)
        pStmtUpd.setString(2, "WS_UPDATE")
        pStmtUpd.setInt(3, executionId)
        pStmtUpd.executeUpdate()
      }
      val message = s"orders sent via service call- projecktId:${projId}, orderDate:${ordDate}, deliveryDate:${deliveryDate}, exportType:${exportType}"
      writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_WS_EXPORT, message,
        RootAppConstants.PRIORITY_INFO, null, con)
    } catch {
      case e: Exception => {
        val message = s"failed sending orders via service call- projecktId:${projId}, orderDate:${ordDate}, deliveryDate:${deliveryDate}, exportType:${exportType}"
        writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, message, RootAppConstants.PRIORITY_ERROR, e.toString(), con)
        throw e
      }
    } finally {
      if (pStmtSelect != null) pStmtSelect.close()
      if (pStmtInsert != null) pStmtInsert.close()
      if (pStmtUpd != null) pStmtUpd.close()
      if (rs != null) rs.close()
    }

  } // end of export control for BBXD


  def getAllUpdateOrders4BBxDRush(listOfVTOOrders: ListBuffer[VTOOrderEntity],
                                    hoGln: String, supplierNo: Int, artMd: HashMap[ArtVarGeb, ArticleInfoEntity], con: Connection,isPaxd: Boolean = false): ListBuffer[VTOArticleEntity] = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var previousOrderNo = 0L
    var headerEnty: VTOOrderHeaderEntity = null
    val lineEntyList = ListBuffer[VTOOrderLineEntity]()
    val articleEntityList = ListBuffer[VTOArticleEntity]()
    try {
      log.debug("sendOrderUpdateQryBBxDRush :" + sendOrderUpdateQryBBxDRush)
      pStmt = con.prepareStatement(sendOrderUpdateQryBBxDRush)
      pStmt.setInt(1, supplierNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val projectId = rs.getLong("projectId")
        val puar = rs.getInt("eksg")
        val orderDay = rs.getDate("ordDate")
        val deliveryDate = rs.getDate("liefer_dat")
        val dcNo = rs.getInt("dcNr")
        val orderNo = rs.getLong("orderNo")
        
        val tid = rs.getLong("tid")
        val best_status=rs.getString("best_status")
        val stHierLfd = rs.getInt("hier_lfd")
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("var")
        val gebiNr = rs.getInt("gebiNr")
        
        val actualQty = rs.getBigDecimal("orderQty")
        val buyingPriceEuro = rs.getBigDecimal("price")
        val mrp = rs.getBigDecimal("mrp")
        val vat = rs.getBigDecimal("vat")
        val status = rs.getInt("status")
        val ordType = rs.getString("ordTyp")
        val cot = rs.getInt("cot")
        val storeILNNumber =rs.getInt("miab_menge")
        val subSysNo = rs.getInt("subsys_art_nr")
        val artId = ArtVarGeb(artNr, varNr, gebiNr)
        val (sortText, grossenText, artDesc) = artMd.get(artId) match {
          case Some(x) => (x.sortText, x.sizeText, x.articleDescription)
          case None    => ("", "", "")
        }
        val newDeliveryDc = getDeliverDayDc(dcNo,supplierNo)
        val iln_warenempfaenger = getiln_warenempfaengerNumber(con, if(newDeliveryDc != 0)newDeliveryDc else dcNo, deliveryDate)
        if (previousOrderNo != orderNo) {
          if (lineEntyList != null && !lineEntyList.isEmpty && lineEntyList.size > 0) {
            val vtoOrderEnty = new VTOOrderEntity()
            vtoOrderEnty.setHeaderDataEntity(headerEnty)
            vtoOrderEnty.setLineDataEntity(asJavaList(lineEntyList.toList));
            listOfVTOOrders += (vtoOrderEnty);
            lineEntyList.clear()
          }
          val deliverDateForSupplier = calLeadtimeCorrDelDateForDC(dcNo, deliveryDate, con)
          val EdiKzNdiln_warenlieferant = getEdiKzNdiln_warenlieferant(con, supplierNo, deliveryDate)
          val iln_warenlieferant = EdiKzNdiln_warenlieferant._2
          headerEnty = getExportProducerHeader(iln_warenlieferant, iln_warenempfaenger, if(!isPaxd) null else storeILNNumber.toString(), supplierNo,
            orderNo, deliverDateForSupplier, hoGln, 0, isPaxd, false, con)
          previousOrderNo = orderNo
        }

        val priceType = getPriceType(puar, con)

        val lineEnty = getOrderLineData(iln_warenempfaenger, artNr, varNr, gebiNr, orderNo, supplierNo, dcNo, slHierarchyNr,
          actualQty, buyingPriceEuro, mrp, vat, orderDay, deliveryDate, ordType, priceType, subSysNo, if(null==sortText) "" else sortText, if(null==grossenText) "" else grossenText, artDesc, con)
        lineEntyList += (lineEnty)

        val vtoArtEnty = VTOArticleEntity(projectId, puar, orderNo, ordType, cot, artNr, varNr, gebiNr, tid, 0L, supplierNo,
          dcNo, status, 0, orderDay, deliveryDate,best_status, 0)
        articleEntityList += (vtoArtEnty)

      } // end of while
      if (rs.isAfterLast()) {
        if (lineEntyList != null && !lineEntyList.isEmpty && lineEntyList.size > 0) {
          val vtoOrderEnty = new VTOOrderEntity()
          vtoOrderEnty.setHeaderDataEntity(headerEnty)
          vtoOrderEnty.setLineDataEntity(asJavaList(lineEntyList.toList));
          listOfVTOOrders += (vtoOrderEnty);
          lineEntyList.clear()
        }
      }
    } catch {
      case sqlE: SQLException => log.error(" getAllUpdateOrders4BBxDRush()  failed:", sqlE)
      case e: Exception       => log.error(" getAllUpdateOrders4BBxDRush()  failed:", e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    articleEntityList
  }
  
  

  def getAllUpdateOrdersForSTOC(listOfVTOOrders: ListBuffer[VTOOrderEntity],
                                hoGln: String, supplierNo: Int, artMd: HashMap[ArtVarGeb, ArticleInfoEntity], con: Connection): ListBuffer[VTOArticleEntity] = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var previousOrderNo = 0L
    var headerEnty: VTOOrderHeaderEntity = null
    val lineEntyList = ListBuffer[VTOOrderLineEntity]()
    val articleEntityList = ListBuffer[VTOArticleEntity]()
    try {
      log.debug("sendOrderUpdateForSTOCOrders :" + sendOrderUpdateForSTOCOrders)
      pStmt = con.prepareStatement(sendOrderUpdateForSTOCOrders)
      pStmt.setInt(1, supplierNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val projectId = rs.getLong("projectId")
        val puar = rs.getInt("eksg")
        val ordType = rs.getString("ordType")
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val gebiNr = rs.getInt("gebiNr")
        val orderDay = rs.getDate("orderDate")
        val deliveryDate = rs.getDate("deliveryDate")
        val orderNo = rs.getLong("orderNo")
        val dcNr = rs.getInt("dcNr")
        val tid = rs.getLong("tid")
        val actualQty = rs.getBigDecimal("orderQty")
        val buyingPriceEuro = rs.getBigDecimal("price")
        val mrp = rs.getBigDecimal("mrp")
        val vat = rs.getBigDecimal("vat")
        val cot = rs.getInt("cot")
        val supplierNo = rs.getInt("supplier")
        val subSysNo = rs.getInt("subsys_art_nr")
        val status = 0
        val best_status=rs.getString("best_status")
        val artId = ArtVarGeb(artNr, varNr, gebiNr)
        val (sortText, grossenText, artDesc) = artMd.get(artId) match {
          case Some(x) => (x.sortText, x.sizeText, x.articleDescription)
          case None    => ("", "", "")
        }
        val newDeliveryDc = getDeliverDayDc(dcNr,supplierNo)
        val iln_warenempfaenger = getiln_warenempfaengerNumber(con, if(newDeliveryDc != 0)newDeliveryDc else dcNr, deliveryDate)
        if (previousOrderNo != orderNo) {
          if (lineEntyList != null && !lineEntyList.isEmpty && lineEntyList.size > 0) {
            val vtoOrderEnty = new VTOOrderEntity()
            vtoOrderEnty.setHeaderDataEntity(headerEnty)
            vtoOrderEnty.setLineDataEntity(asJavaList(lineEntyList.toList));
            listOfVTOOrders += (vtoOrderEnty);
            lineEntyList.clear()
          }
          val EdiKzNdiln_warenlieferant = getEdiKzNdiln_warenlieferant(con, supplierNo, deliveryDate)
          val iln_warenlieferant = EdiKzNdiln_warenlieferant._2
          headerEnty = getExportProducerHeader(iln_warenlieferant, iln_warenempfaenger, null, supplierNo,
            orderNo, deliveryDate, hoGln, 0, false, false, con)
          previousOrderNo = orderNo
        }

        val priceType = getPriceType(puar, con)

        val lineEnty = getOrderLineData(iln_warenempfaenger, artNr, varNr, gebiNr, orderNo, supplierNo, dcNr, slHierarchyNr,
          actualQty, buyingPriceEuro, mrp, vat, orderDay, deliveryDate, ordType, priceType, subSysNo, if(null==sortText) "" else sortText, if(null==grossenText) "" else grossenText, artDesc, con)
        lineEntyList += (lineEnty)

        val vtoArtEnty = VTOArticleEntity(projectId, puar, orderNo, ordType, cot, artNr, varNr, gebiNr, tid, 0L, supplierNo,
          dcNr, status, 0, orderDay, deliveryDate,best_status, 0)
        articleEntityList += (vtoArtEnty)
      } // end of while
      if (rs.isAfterLast()) {
        if (lineEntyList != null && !lineEntyList.isEmpty && lineEntyList.size > 0) {
          val vtoOrderEnty = new VTOOrderEntity()
          vtoOrderEnty.setHeaderDataEntity(headerEnty)
          vtoOrderEnty.setLineDataEntity(asJavaList(lineEntyList.toList));
          listOfVTOOrders += (vtoOrderEnty);
          lineEntyList.clear()
        }
      }
    } catch {
      case sqlE: SQLException => log.error(" getAllUpdateOrdersForSTOC()  failed:", sqlE)
      case e: Exception       => log.error(" getAllUpdateOrdersForSTOC()  failed:", e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    articleEntityList
  }

  /**Get DefaultValue For BewBubp*/
  def getDefaultValueForBewBubp(con: Connection): Double = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var text: Double = 0
    try {
      if (con != null) {
        pStmt = con.prepareStatement(defaultBewBubpQry)
        log.debug("GetDefaultValueForBewBubp" + defaultBewBubpQry)
        rs = pStmt.executeQuery()
        if (rs.next()) text = rs.getDouble("text")
      }
    } catch {
      case sqlE: SQLException => log.error("GetTempTableSequence is failed:", sqlE)
      case e: Throwable       => log.error("GetTempTableSequence is failed:", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of try
    text
  }

  /**Get The Supplier Bubp price */
  def getSupplierBewBubp(supplierNumber: JBigInteger, selectionDate: Date, con: Connection): Double = {
    var pstmt: PreparedStatement = null
    var bewBubp: Double = 0
    var rs: ResultSet = null
    try {
      if (supplierNumber != null) {
        pstmt = con.prepareStatement(bewBubpQry)
        log.debug("GetSupplierBewBubp" + bewBubpQry)
        pstmt.setBigDecimal(1, new JBigDecimal(supplierNumber))
        pstmt.setDate(2, DateUtil.toSqlDate(selectionDate))
        rs = pstmt.executeQuery()
        while (rs.next()) bewBubp = rs.getDouble("bew_bubp")
        if (bewBubp == 0 || bewBubp == 0) bewBubp = this.getDefaultValueForBewBubp(con)
      } else bewBubp = this.getDefaultValueForBewBubp(con);
      bewBubp
    } catch {
      case sqlE: SQLException => log.error("getSupplierBewBubp() is failed:", sqlE)
      case e: Throwable       => log.error("getSupplierBewBubp() is failed:", e)
    } finally {
      if(rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of try
    bewBubp
  }

  /** Calculated The Selected Data*/

  def calculateSelectionDate(orderDate: Date, deliveryDate: Date, checkOnlyDeliveryDateStore: Boolean,
                             supplierNumber: JBigInteger, orderType: String, con: Connection): Date = {
    var selectionDate: Date = null
    val orGlue = new OrderReportsTabGlue()
    val actualParamConfig = orGlue.loadOrderReportsParam()
    val bewBubp = getSupplierBewBubp(supplierNumber, deliveryDate, con)
    if (bewBubp == 0) {
      /**Need to check the legacy and work out here*/
    } else {
      if (bewBubp.intValue() == 2) selectionDate = orderDate
      else if (bewBubp.intValue() == 1) {
        if (orderType == RootAppConstants.BBXD_TYP || orderType == RootAppConstants.RUSH_TYP) {
          selectionDate = SCCommonUtil.calLeadtimeCorrDelDate(actualParamConfig.considerSundayForLeadtimeCorrection,
            actualParamConfig.correctionLeadtimeBBXDOrder, deliveryDate)
          if (selectionDate.before(orderDate))
            selectionDate = orderDate
        } else {
          selectionDate = deliveryDate
        }
      } else selectionDate = orderDate
    }
    selectionDate
  }

  def getNBPnNNBP(artNr: Int, variant: Int, gebi: Int, bestell_Date: Date, lief_nr: Int, log_Lief_nr: Int,
                  bubpVale: Float, hierLfd_vl: Int, menge: Int, priceType: String, logs: String, deliveryDate: Date, con: Connection): Float = {
    var nbp = 0.0f
    var nnbp = 0.0f
    var result = 0.0f
    var stmt: CallableStatement = null
    try {
      stmt = con.prepareCall("{call zb150k01.set_bubp_nnek_reke4storemmsdc(?,?,?,?,?,?,?,?,?,?,?,?,?)}")
      stmt.setInt(1, artNr);
      stmt.setInt(2, variant);
      stmt.setInt(3, gebi);
      stmt.setDate(4, DateUtil.toSqlDate(bestell_Date))
      stmt.setInt(5, lief_nr);
      stmt.setInt(6, log_Lief_nr);
      stmt.setFloat(7, bubpVale);
      stmt.setInt(8, hierLfd_vl);
      stmt.setInt(9, menge);
      stmt.setString(10, logs);
      stmt.registerOutParameter(11, java.sql.Types.FLOAT);
      stmt.registerOutParameter(12, java.sql.Types.FLOAT);
      stmt.setDate(13, DateUtil.toSqlDate(deliveryDate))
      stmt.execute();
      nbp = stmt.getFloat(11)
      nnbp = stmt.getFloat(12)
      if (priceType == RootAppConstants.NBP) result = nbp else result = nnbp
    } catch {
      case sqlE: SQLException => log.error("getNBPnNNBP() operation isfailed", sqlE)
      case e: Exception       => log.error("getNBPnNNBP() operation has failed of SCGlue", e)
    } finally {
      if (stmt != null) stmt.close()
    }
    result
  }

  /*To get DChierlfd */

  def getDcHierlfd(dcNr: Int, con: Connection): Int = {
    var dcHierlfd = 0
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    try {
      prst = con.prepareStatement(dcHierLfdQury)
      prst.setInt(1, dcNr)
      rs = prst.executeQuery()
      if (rs.next) {
        dcHierlfd = rs.getInt("hier_lfd_dc")
      }
    } catch {
      case e: Exception       => log.debug("getDcHierlfd failed: ", e)
      case sqle: SQLException => log.debug("getDchierlfd failed: ", sqle)
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
    }
    dcHierlfd
  } // end of getDcHierlfd

  /**getting article price from master tables*/
  def getArtBuyingPrice(artNr: Int, varNr: Int, gebiNr: Int, suppNr: Integer, dcNr: Int, orderDate: Date,
                        deliveryDate: Date, menge: Int = 0, ordType: String, priceType: String, con: Connection) = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var actualBuyingPrice = BigDecimal.ZERO
    var deldate: Date = new Date
    val selectionDate = calculateSelectionDate(orderDate, deliveryDate, true, JBigInteger.valueOf(suppNr.toLong), ordType, con)
    try {
      if (RootApp.considerMRP) {
        val dcHierlfd = getDcHierlfd(dcNr, con)
        val vkGebiNr = new MRPUtils().getVkGebiNr(artNr, varNr, gebiNr, deliveryDate, con)
        log.debug("bubp4MRPArticlesQuery :" + bubp4MRPArticlesQuery)
        pStmt = con.prepareStatement(bubp4MRPArticlesQuery)
        pStmt.setInt(1, artNr)
        pStmt.setInt(2, varNr)
        pStmt.setInt(3, vkGebiNr)
        pStmt.setInt(4, suppNr)
        pStmt.setInt(5, dcHierlfd)
        pStmt.setDate(6, DateUtil.toSqlDate(selectionDate))
        rs = pStmt.executeQuery()
        while (rs.next()) {
          actualBuyingPrice = rs.getBigDecimal("bubp")
        }
      } else {
        log.debug("artBuyPriceQry2 :" + artBuyPriceQry2)
        pStmt = con.prepareStatement(artBuyPriceQry2)
        pStmt.setInt(1, artNr)
        pStmt.setInt(2, varNr)
        pStmt.setDate(3, DateUtil.toSqlDate(selectionDate))
        pStmt.setInt(4, suppNr)
        rs = pStmt.executeQuery()
        while (rs.next()) {
          actualBuyingPrice = rs.getBigDecimal("stgrp_eur")
        }
      }
      if (deliveryDate != null)
        deldate = deliveryDate
      else
        deldate = DateUtil.getNextDayDate(new Date)
      if (priceType.equalsIgnoreCase("BUBP")) actualBuyingPrice
      else actualBuyingPrice = new BigDecimal(getNBPnNNBP(artNr, varNr, gebiNr, orderDate, suppNr.intValue(),
        dcNr, actualBuyingPrice.floatValue(), RootApp.vl_HierLfd, menge, priceType, "Log", deldate, con))
    } catch {
      case e: Exception => log.error("getArtBuyingPrice operation failed", e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    actualBuyingPrice
  }

  def getPriceType(puar: Int, con: Connection): String = {
    var priceType: String = RootAppConstants.BUBP
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug("bubpnbupQuery :" + bubpnbupQuery)
      prst = con.prepareStatement(bubpnbupQuery)
      prst.setInt(1, puar)
      rs = prst.executeQuery()
      if (rs.next) {
        priceType = rs.getString("price_type")
      }
    } catch {
      case e: Exception       => log.debug("getPriceType failed: ", e)
      case sqle: SQLException => log.debug("getPriceType failed: ", sqle)
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
    }
    priceType
  }

  def findNBPOnOrdersForSuppliers(suppliers: ListBuffer[JBigInteger], hierarchyNumber: JBigInteger, orderDate: Date, con: Connection): scala.collection.mutable.HashMap[Int, Int] = {
    val returnMap = scala.collection.mutable.HashMap[Int, Int]()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      if (orderDate != null && hierarchyNumber != null) {
        pStmt = con.prepareStatement(dbLinkQuery)
        log.debug("findNBPOnOrdersForSuppliers" + dbLinkQuery)
        pStmt.setString(1, hierarchyNumber.toString())
        pStmt.setDate(2, DateUtil.toSqlDate(orderDate))
        var dbLink: String = null
        rs = pStmt.executeQuery()
        while (rs.next()) {
          dbLink = rs.getString("dbLink")
        } //end of while
        val queryString = new StringBuffer()
        queryString.append(supplrQuery1)
        if (dbLink != null && "".compareTo(dbLink) != 0)
          queryString.append("" + dbLink)
        queryString.append(supplrQuery2)
        if (suppliers != null) {
          if (!suppliers.isEmpty) {
            for (supplierNumber <- suppliers) {
              queryString.append(supplierNumber)
              queryString.append(",")
            }
            queryString.deleteCharAt(queryString.length() - 1)
          } else {
            queryString.append("0000")
          }
          queryString.append("))")
        }
        pStmt = con.prepareStatement(queryString.toString())
        log.debug("findNBPOnOrdersForSuppliers" + queryString)
        pStmt.setDate(1, DateUtil.toSqlDate(orderDate))
        pStmt.setString(2, hierarchyNumber.toString())
        rs = pStmt.executeQuery()
        val queryList = ListBuffer[String]()
        while (rs.next()) {
          val supplier = rs.getInt("lief_nr")
          val nbpOnOrder = if (rs.getString("druck_reke") != null) rs.getInt("druck_reke") else 0
          if (rs.getString("lief_nr") != null) { returnMap.put(supplier, nbpOnOrder) }
        }
      }
    } catch {
      case e: Exception => {
        if (suppliers != null) {
          if (!suppliers.isEmpty) {
            for (supplierNumber <- suppliers) {
              returnMap.put(supplierNumber.toInt, 1)
            }
          }
        }
        log.error("findNBPOnOrdersForSuppliers", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    returnMap
  }
  
   def updateBestxd_id4Resend(articleEntityList: ListBuffer[VTOArticleEntity], query: String, con: Connection, isDSD: Boolean=false) {
    var pStmt: PreparedStatement = null
    try {
      
      pStmt = con.prepareStatement(query)
      articleEntityList.filter(_.bestell_xd_id == 3).groupBy(_.orderNo).foreach(ele => {
        pStmt.setInt(1, 2)
        if(isDSD)pStmt.setString(2, "%" + ele._1.toString)
        else pStmt.setLong(2, ele._1)
        pStmt.addBatch()
      })
      pStmt.executeBatch()
    } catch {
      case sqlE: SQLException =>
        log.error(" updateBestxd_id4DSDResend failed:", sqlE); throw sqlE
      case e: Exception       => log.error("updateBestxd_id4DSDResend  failed:", e); throw e
    } finally {
      if (pStmt != null) pStmt.close()
    }
  }

  def updateHeaderStatusForBBXDRUSHAndSTOC(articleEntityList: ListBuffer[VTOArticleEntity], con: Connection) {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updateHeadStatus)
      articleEntityList.groupBy(_.orderNo).foreach(ele => {
        if(ele._2.head.best_status==RootAppConstants.STATUS_DAT_UPD || ele._2.head.best_status==RootAppConstants.STATUS_PRE_DEL)
        pStmt.setInt(1, 2)
        else 
          pStmt.setInt(1, 1)
          
        pStmt.setLong(2, ele._1)
        pStmt.addBatch()
      })
      pStmt.executeBatch()
    } catch {
      case sqlE: SQLException => log.error(" updateHeaderStatusForBBXDRUSHAndSTOC failed:", sqlE); throw sqlE
      case e: Exception       => log.error("updateHeaderStatusForBBXDRUSHAndSTOC  failed:", e); throw e
    } finally {
      if (pStmt != null) pStmt.close()
    }
  }

  def updateStatusForBBXDRUSHOrders(articleEntityList: ListBuffer[VTOArticleEntity], con: Connection) {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updStatus4WS)
      articleEntityList.groupBy(_.orderNo).foreach(ele => {
        pStmt.setLong(1, ele._1)
        pStmt.addBatch()
      })
      pStmt.executeBatch()
    } catch {
      case sqlE: SQLException => log.error(" updateStatusForBBXDRUSHOrders failed:", sqlE); throw sqlE
      case e: Exception       => log.error("updateStatusForBBXDRUSHOrders  failed:", e); throw e
    } finally {
      if (pStmt != null) pStmt.close()
    }
  }

  def updateStatusForSTOCOrders(articleEntityList: ListBuffer[VTOArticleEntity], con: Connection) {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(upStatus4WSPreOrd)
      articleEntityList.groupBy(_.orderNo).foreach(ele => {
        pStmt.setLong(1, ele._1)
        pStmt.addBatch()
      })
      pStmt.executeBatch()
    } catch {
      case sqlE: SQLException => log.error(" updateStatusForSTOCOrders failed:", sqlE); throw sqlE
      case e: Exception       => log.error("updateStatusForSTOCOrders  failed:", e); throw e
    } finally {
      if (pStmt != null) pStmt.close()
    }
  }

  /**  Messages Write in The Table*/

  def writeInMesgTable(messageType: String, message: String, priority: String, sqlError: String, con: Connection) = {
    var stmt: CallableStatement = null
    try {
      stmt = con.prepareCall("{call ZB010K01.log_msg(?,?,?,?)}")
      log.debug("Write InMesg Table" + message)
      stmt.setString(1, messageType);
      stmt.setString(2, message);
      stmt.setString(3, priority);
      stmt.setString(4, sqlError);
      stmt.execute();
    } catch {
      case sqlE: SQLException => log.error("writeInMesgTable() operation isfailed",sqlE)
      case e: Exception       => log.error("writeInMesgTable() operation has failed of SCGlue", e)
    } finally {
      if (stmt != null) stmt.close()
    }
  }

  /** getting all VTO suppliers list from DB*/
  def getVTOSuppList(con: Connection): ListBuffer[Int] = {
    val vtoSuppList = ListBuffer[Int]()
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      log.debug("Get VTOSuppList Qry " + vtoSupQry)
      pStmt = con.prepareStatement(vtoSupQry)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        vtoSuppList.+=(rs.getInt("vtoSup"))
      }
    } catch {
      case e: Exception =>  log.error("getVTOSuppList() has Failed",e)  
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    vtoSuppList
  }
  
  def toLong(value: String): Option[Long] = {
    try {
      Some(value.trim().toLong)
    } catch {
      case e: NumberFormatException   => None
      case npEx: NullPointerException => None
    }
  }

  def toInt(value: String): Option[Int] = {
    try {
      Some(value.trim().toInt)
    } catch {
      case e: NumberFormatException   => None
      case npEx: NullPointerException => None
    }
  }

  /*********************************************************SQL Queries********************************************************************/

  def qryForBBXDAndRUSH = """
  
 SELECT  o.bestell_typ ordTyp, o.bestell_dat ordDate,o.liefer_dat,o.lager_lief_nr dcNr, o.bestell_nr orderNo, oa.art_nr artNr, oa.var, oa.gebi_nr gebiNr, SUM (sa.akt_menge_1) orderQty,
         oa.ek_preis_eur price, o.PROJEKT_XD_ID projectId,
           o.erste_zweite_lief_kz cot,sa.subsys_art_nr, eksg.eksg eksg,
          o.status, oa.mrp, oa.ststz vat, o.tid,o.hier_lfd,sa.miab_menge, o.bestellung_xd_id
    FROM zb_bestellung o, zb_lief_bestellung oa, zb_bkz_verteilung sa, zb_eksg_xd eksg
   WHERE o.tid = oa.tid
     AND sa.tid_lief = o.tid
     and o.eksg_xd_id =eksg.eksg_xd_id
     AND sa.projektartikel_xd_id = oa.projektartikel_xd_id
     AND sa.akt_menge_1 >=0
     AND o.bestell_dat =trunc(sysdate)
     AND o.lief_nr = ?
     AND o.bestell_typ in ('BBSU','RUSU')
     
     """+
    (if (!resend) " AND (sa.status_export_mdls = 'WWS' or sa.status_export_store = 'WWS' or o.BESTELLUNG_XD_ID =3 )" else " and nvl(sa.status_export_mdls,'NEW') not in ('NEW','WWS') ") +
    """  
      GROUP BY  o.bestell_typ, o.bestell_dat,o.bestell_typ, o.lager_lief_nr, o.bestell_nr, oa.art_nr, oa.var, oa.gebi_nr, oa.ek_preis_eur,oa.mrp,oa.ststz,o.status, o.tid,
      o.PROJEKT_XD_ID ,   o.erste_zweite_lief_kz ,sa.subsys_art_nr, eksg.eksg ,o.liefer_dat,o.hier_lfd,sa.miab_menge, o.bestellung_xd_id
      ORDER BY  o.bestell_nr, o.lager_lief_nr
    """
  
   /**
   * Query to get DSD Orders
   */
  def qryForDSDOrders(ord:Long) = """
     
       SELECT eksg.eksg eksg
              , zlb.art_nr artNr
              , zlb.var    varNr
              , zlb.gebi_nr gebiNr
              , zb.bestell_dat orderDate
              , zb.liefer_dat deliveryDate
              , zlb.soll_menge orderQty
              , substr(zb.bestell_nr,-9,9)  orderNo
              , zb.lief_nr supplier
              , zlb.ek_preis_eur price
               ,zlb.mrp mrp
              ,zlb.ststz vat
              ,zb.hier_lfd stHierLfd
              ,bkz.bkz sid
              ,zb.tid tid
              ,zb.PROJEKT_XD_ID projectId
              ,zb.erste_zweite_lief_kz cot
              ,zb.bestell_typ ordType
              ,zlb.subsys_art_nr
              ,zb.BESTELLUNG_XD_ID
           FROM ZB_BESTELLUNG         zb
              , ZB_LIEF_BESTELLUNG     zlb
              , zb_eksg_xd                    eksg
              , zb_rt_bkz2_view bkz
          WHERE 1=1
              and  zb.lief_nr                  = ?
              and bestell_dat = trunc(sysdate)
              and zb.bestell_typ ='DSD'
              and eksg.eksg_xd_id   = zb.eksg_xd_id
              and zlb.tid       = zb.tid
              and bkz.hier_lfd=zb.hier_lfd
              and trunc(sysdate) between bkz.gueltig_ab and bkz.gueltig_bis """ +
    ((resend) match {
      case true  => if(ord!= -1) " and nvl(zlb.artikel_status,'NEW') != 'WWS' and zb.bestell_nr like '%"+ord+"%' " else " and nvl(zlb.artikel_status,'NEW') != 'WWS' "
      case false => " and (nvl(zlb.artikel_status,'NEW')='WWS' or zb.BESTELLUNG_XD_ID =3) "
    }) +
    """ and zb.bestell_status='EXP'
              and nvl(zlb.soll_menge,0)>0 
              order by zb.bestell_nr """

  /**
   * Query to get STOC Orders
   */

  def qryForStockOrders = """
    
      SELECT O.PROJEKT_VL_XD_ID
               , O.BESTELL_NR         orderNo
               , OA.VORBEST_XD_ID      oldOrdNr  --- In case of aricle move to different assortment
               , O.LIEF_NR    supplier
               , O.LIEFER_DAT deliveryDate
               , O.LAGER_LIEF_NR dcNr
               , OA.BESTELL_MENGE      orderQty
               , OA.EK_PREIS_EUR       price
               , OA.ART_NR artNr
               , OA.VAR    varNr
               , OA.GEBI_NR gebiNr
               , O.BESTELL_DAT        orderDate
               , O.TID
               , O.BESTELL_STATUS
               , OA. ARTIKEL_STATUS
               , OA.MRP mrp                              
               , OA.STSTZ vat                            
               , OA.EK_MWST 
               , OA.tid tid
               ,O.PROJEKT_XD_ID projectId
               ,O.erste_zweite_lief_kz cot
               ,O.bestell_typ ordType
               ,eksg.eksg eksg
               ,OA.subsys_art_nr
               ,o.BESTELLUNG_XD_ID 
                 FROM ZB_BESTELLUNG O
                     ,ZB_LIEF_BESTELLUNG OA
                     , zb_eksg_xd                    eksg
                 WHERE O.TID            = OA.TID
                   and O.BESTELL_TYP    = 'STOC'
                   and o.bestell_dat = trunc(sysdate)
                   and eksg.eksg_xd_id   = O.eksg_xd_id
                   and o.bestell_status in ('EXP','DEL','PRE_DEL')
                   and O.lief_nr     = ?
                   and  OA.BESTELL_MENGE >=0 """ +
    ((resend) match {
      case true  => " and (nvl(artikel_status,'NEW') in ('NEW','EXP') or  (OA.bestellung_xd_id>1 or O.bestellung_xd_id>1)) "
      case false => " and (nvl(artikel_status,'NEW') in ('WWS') or o.BESTELLUNG_XD_ID =3) "
    })+""" order by o.bestell_nr """

  /**
   * Query to get HoGln
   */
  val hierLfdVonQry = """ select BBNNR as nHoGln
                   from zb_rt_bkz2_view t 
                   where t.hier_lfd = ?
                   and trunc(?) between t.gueltig_ab and t.gueltig_bis """

  val supplierEdiInfoQuery = """ SELECT iln_nr , edi_kz FROM zb_lieferant_view
                 WHERE lief_nr = ?
                 AND ? BETWEEN komm_partner_gueltig_ab AND komm_partner_gueltig_bis
                 AND ? BETWEEN adress_gueltig_ab AND adress_gueltig_bis
                 AND ? BETWEEN lm8_gueltig_ab AND lm8_gueltig_bis
                """

  val DCInfoQuery = """ 
                SELECT iln_nr FROM zb_lieferant_view
                 WHERE lief_nr = ?
                 AND ? BETWEEN komm_partner_gueltig_ab AND komm_partner_gueltig_bis
                 AND ? BETWEEN adress_gueltig_ab AND adress_gueltig_bis
                 AND ? BETWEEN lm8_gueltig_ab AND lm8_gueltig_bis
                
            """
  /**
   * Query to get ean number
   */
  val eanQry = """ SELECT ean 
                      FROM ma_ean_best_dat best 
                      WHERE best.art_nr = ? 
                        AND best.var = ? 
                        AND best.gebi_nr = ? 
                        AND best.lief_nr = ? 
                        AND ? BETWEEN best.gueltig_ab AND best.gueltig_bis
                """
  /**
   * Query to get art_nr_lief number
   */
  val artSuplrQry = """ SELECT art_nr_lief 
                      FROM ma_var_ek_gebi_lief_dat
                        WHERE art_nr = ? 
                        AND var = ? 
                        AND gebi_nr = ? 
                        AND lief_nr = ? 
                        AND trunc(?) BETWEEN gueltig_ab AND gueltig_bis
            """
  /**
   * Query to get sortentext, groessentext and articledescription
   */
  val sortentxtQry = """ SELECT sorten_text, 
                      groessen_text, 
                      art_bez 
                      FROM zb_artikel_view 
                        WHERE art_nr = ? 
                        AND var = ? 
                        AND gebi_nr = ? 
                        AND ? BETWEEN maj_gueltig_ab AND maj_gueltig_bis 
                        AND ? BETWEEN max_gueltig_ab AND max_gueltig_bis 
                        AND ? BETWEEN mam_gueltig_ab AND mam_gueltig_bis
                """
  /**
   * Query to get  articledescription
   */
  val artDescForPrefLanguage = """
     select art_bez from MA_WW_DAT_ML 
where 1=1
AND SPRACH_KZ = ?
AND art_nr = ?
AND trunc(?) between gueltig_ab and gueltig_bis
     """
  /**
   * Query to get sortentext and groessentext
   */
  val sortenGosentxtForPrefLanguage = """
   select sorten_text, groessen_text 
from MA_VAR_DAT_ML
where 1=1
AND SPRACH_KZ = ?
AND art_nr = ?
AND var = ?
AND trunc(?) between gueltig_ab and gueltig_bis
    """

  val subsysArtNoQry = " select ZB150K01.getSubsysNr(?, ?, ?, sysdate, ?) subsys_art_nr from dual "

  val forigenSuppCheckQry = """
    select distinct a.lief_nr supp,b.komm_sprache lang
      from bd_adressen b, li_lieferant a
            where b.adr_sl =a.w11_adr_sl
            and a.lief_nr = ?
            and  trunc(sysdate) between trunc(b.gueltig_ab) and trunc(b.gueltig_bis)
            and rownum =1
    """

  val distGlnQuery = """select    
                a.lief_nr,     
                a.iln_nr ILN_LIEFERANT,    
                nvl(b.iln_nr, 0000000000000) DIST_GLN    
                from li_allg a,    
                li_lager b   
                where trunc(?) between a.gueltig_ab and a.gueltig_bis    
                and a.lief_nr = b.lief_nr    
                and a.lief_nr in (?)
                and b.lag_nr = 1   
                order by 1,2"""
  /**
   * Query tO get verp_art
   */
  val uc4artQry = """  SELECT uc4_verp_art 
                      FROM ma_gebi_log_dat 
                        WHERE art_nr = ? 
                        AND gebi_nr = ? 
                      AND ? BETWEEN gueltig_ab AND gueltig_bis
                """

  /**
   * Query tO get MOQ and FACTOR for the  article and Supplier
   */
  val artSuppMOQFactorQuery = """
                SELECT moq, isMultiple
                FROM (SELECT   NVL (mhve.miab_menge, 1) AS moq,
                               NVL (mhve.vielf_kz, 1) AS isMultiple
                          FROM ma_hier_var_ek_gebi_lief_dt mhve
                         WHERE 1 = 1
                           AND TRUNC (SYSDATE) BETWEEN TRUNC (mhve.gueltig_ab)
                                                   AND TRUNC (mhve.gueltig_bis)
                           AND (mhve.hier_lfd = 0 OR mhve.hier_lfd IN (SELECT hier_lfd FROM zb_vl WHERE kz_aktiv = 1))
                           AND art_nr = ?
                           AND var = ?
                           AND gebi_nr = ?
                           AND lief_nr = ?
                      ORDER BY mhve.hier_lfd DESC)
               WHERE ROWNUM = 1
              """
  /**
   * Query to get StoreILNNumber
   */
  val storeILNNrQuery = """ SELECT DISTINCT sto.bbnnr as storeILNNumber
                  FROM zb_rt_bkz2_view sto
                      WHERE sto.bkz = ?
                       and trunc(?) between sto.gueltig_ab and sto.gueltig_bis
                    """
  /**
   * Query to update export status of store & MDLS for BBXD & RUSH
   */
    val qryForUpdateStatusOFBBXDRush = """
          update zb_bkz_verteilung zbv set status_export_mdls=?, status_export_store=? ,aend_pers_nr='WS_CALL',LETZ_AEND_DAT=sysdate
              where 1=1
              and zbv.art_nr = ?
              and zbv.var = ?
              and zbv.gebi_nr= ?
              and zbv.akt_menge_1>0
              and zbv.tid_lief=?
              and zbv.status_export_mdls='WWS'
              
    """
  /**
   * Query to update export status of artikel For DSD & STOC
   */
  val qryForUpdateStatusDSDOrders = """
      update ZB_LIEF_BESTELLUNG zb set ARTIKEL_STATUS=?, aend_pers_nr='WS_CALL',LETZ_AEND_DAT=sysdate
                  where 1=1  
                  and zb.ART_NR = ?
                  and zb.var = ?
                  and zb.gebi_nr = ?
                  and zb.tid = ?
                  
    """
  
  val qryForUpdateStatusSTOCOrders = """
      update ZB_LIEF_BESTELLUNG zb set ARTIKEL_STATUS=?,aend_pers_nr='WS_CALL',LETZ_AEND_DAT=sysdate
                  where 1=1  
                  and zb.ART_NR = ?
                  and zb.var = ?
                  and zb.gebi_nr = ?
                  and zb.tid = ?
                  
    """

  val getExpContronId = """
      SELECT t_export_steuerung_xd_id as ecId
             FROM ZB_t_export_steuerung_xd 
             WHERE liefer_dat = ?
             AND bestell_dat= ?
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
                      markt_hier_lfd,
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
                                HB6_SEQ01.NEXTVAL -- ecId
                                ,trunc(?)  -- order date
                                ,?  -- del date
                                ,?  -- status
                                ,?  -- flag
                                ,?  --markt_hier_lfd for dsd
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
                                 HB6_SEQ01.NEXTVAL  -- ecId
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

  val exportControlSeqIdQry = """SELECT HB6_SEQ01.NEXTVAL as ec_Id FROM dual"""

  val isMDLSExpAllow4PuarQry = """ select hold_mdls_exp as ExpAllow from zb_eksg_xd where eksg = ? """

  def getExpControlId(expNr: Int) = """
      SELECT t_export_steuerung_xd_id as ecId, status
             FROM ZB_t_export_steuerung_xd 
             WHERE liefer_dat = ?
             AND bestell_dat= ?
             AND exp_typ = ?
             AND erste_zweite_lief_kz = ?
             AND vl_hier_lfd = ?
             AND project_xd_id = ? 
             AND exp_nr  """ +
    ((expNr != 0) match {
      case true => "= " + expNr
      case _    => "is null"
    })

  val updateExpControlId = """
              Update ZB_t_export_steuerung_xd 
             set status = ?
             ,  aend_pers_nr =?
             , letz_aend_dat =sysdate
             WHERE  t_export_steuerung_xd_id=?"""

 
  val sendOrderUpdateForSTOCOrders = """
   
   select  b.PROJEKT_VL_XD_ID,
   b.BESTELL_NR orderNo,
   l.VORBEST_XD_ID,
   b.LIEF_NR    supplier,
   b.LIEFER_DAT deliveryDate,
   b.LAGER_LIEF_NR dcNr,
   l.BESTELL_MENGE      orderQty,
   l.EK_PREIS_EUR       price,
   l.ART_NR artNr,
   l.VAR    varNr,
   l.GEBI_NR gebiNr,
   b.BESTELL_DAT        orderDate,
   b.TID,
   b.BESTELL_STATUS  best_status,
   l.ARTIKEL_STATUS,
   l.MRP mrp,
   l.STSTZ vat,
   l.EK_MWST ,
   l.tid tid,
   b.PROJEKT_XD_ID projectId,
   b.erste_zweite_lief_kz cot,
   b.bestell_typ ordType,
   l.subsys_art_nr,
   e.eksg eksg
   from  zb_bestellung b, zb_lief_bestellung l, zb_eksg_xd e
   where 1 = 1 
    and trunc(b.liefer_dat) >= trunc(sysdate) 
    and b.eksg_xd_id   = e.eksg_xd_id
    and b.lief_nr=?
    and l.bestell_typ = 'STOC'
    and b.tid =l.tid
    and (( b.bestell_status ='EXP' and nvl(l.artikel_status,'NEW') in ( 'ADD', 'UPD', 'PR_UPD', 'QU_UPD', 'PRE_DEL','PR_QU_UPD')
    and l.bestellung_xd_id=1)
    or (b.bestell_status in ('PRE_DEL','DAT_UPD') and b.bestellung_xd_id=1))
   order by b.bestell_nr
   """

  /**
   * Query to get default bubp
   */
  val defaultBewBubpQry = """ select text    
                    from li_text 
                    where module  = 'LM501F11'    
                      and arg1    = 'DEFAULT_BUBP'    
                      and lang_id = 'GER' """
  /**
   * Query to get supplier bubp
   */
  val bewBubpQry = """  SELECT bew_bubp  
                FROM li_lts_bewertung_ek_preis  
                WHERE lief_nr = ?  
                AND trunc( ? ) between gueltig_ab and gueltig_bis  
          """

  /**
   * Query to get bubp price
   */
  val bubp4MRPArticlesQuery = """
          select art_nr, var, vk_gebi_nr, mrp_aktiv_kz, mrp_id, ek_preis bubp, 0 mrp_kz, null mrp, null vat, null EK_MWST
              from MA_HIER_MRP_MASTER_VIEW
              where 1=1
                  and art_nr = ?
                  and var = ?
                  and vk_gebi_nr = ?
                  and lief_nr = ?
                  and hier_lfd = ?
                  and  trunc(?) between gueltig_ab and gueltig_bis
          """

  val artBuyPriceQry2 = """ SELECT  mvld.art_nr, 
                    mvld.var, 
                    mvld.stgrp_eur  
                      FROM  ma_var_lief_dat mvld 
                      WHERE mvld.art_nr = ?
                      AND mvld.var = ?
                      AND TRUNC(?) BETWEEN mvld.gueltig_ab AND mvld.gueltig_bis  
                       AND mvld.lief_nr = ?"""

  val dbLinkQuery = """ SELECT zb010k01.get_dblink_md(( SELECT vl.vl 
                           from rt_vl2 vl 
                         WHERE vl.hier_lfd = ? 
                         AND TRUNC(?) BETWEEN vl.gueltig_ab AND vl.gueltig_bis) 
                         ) as dbLink FROM dual """

  val supplrQuery1 = """ SELECT DISTINCT lief_nr, 
                 NVL(druck_reke_vl, 
                 druck_reke_vl0) druck_reke    
                FROM (SELECT best.lief_nr, best.hier_lfd, NVL(best.druck_reke, 0) druck_reke_vl0,    
                        LEAD (NVL(best.druck_reke, 0), 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) druck_reke_vl,
                        LAG (best.hier_lfd, 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) previous_vl,
                        LEAD (best.hier_lfd, 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) next_vl   
                      FROM li_bestell """

  val supplrQuery2 = """ best WHERE  
                  TRUNC(?) BETWEEN best.gueltig_ab AND best.gueltig_bis  
                  AND best.lts_nr = 1  
                  AND best.hier_lfd IN (0, ?)
                  AND best.lief_nr IN ( 
            """
  /**
   * Query to get dc hierLfd
   */
  val dcHierLfdQury = "select hier_lfd_dc from LI_HIER_KOND_PFL_REST_DAT  where lief_nr=?"

  /**
   * Query to get Price type
   */
  val bubpnbupQuery = """ select NVL(price_type,'BUBP') as price_type from zb_eksg_xd where eksg=?"""

  val updStatus4WS = """
    update zb_bkz_verteilung set bestellung_xd_id=2 ,aend_pers_nr='WS_CALL',letz_aend_dat=sysdate
       where tid_lief = (SELECT tid FROM zb_bestellung where bestell_nr = ?)
       and status is not null and status !='EXP' and bestellung_xd_id=1
    """

  val upStatus4WSPreOrd = """
    update zb_lief_bestellung set  bestellung_xd_id=2 ,aend_pers_nr='WS_CALL',letz_aend_dat=sysdate
       where bestell_nr =?
       and nvl(artikel_status,'NEW') in ( 'ADD', 'UPD', 'PR_UPD', 'QU_UPD', 'PRE_DEL','PR_QU_UPD')
       and bestellung_xd_id=1
    """
  val updateHeadStatus = """
    update zb_bestellung set bestellung_xd_id=?  where bestell_nr =?
    """
  
  val updateDSDResendStatus = """update zb_bestellung set bestellung_xd_id=?  where BESTELL_TYP='DSD' and BESTELL_NR like ?"""
  
  val vtoSupQry = """  SELECT distinct LIEF_NR as vtoSup  FROM ZB_supplier where WS_KZ=1 """ 
  val sendOrderUpdateQryBBxDRush = """ 
    SELECT  o.bestell_typ ordTyp, o.bestell_dat ordDate,o.lager_lief_nr dcNr, o.liefer_dat, 
    o.bestell_nr orderNo, oa.art_nr artNr, oa.var, oa.gebi_nr gebiNr, SUM (sa.akt_menge_1) sqty,
    (select sum(b.akt_menge_1) from zb_bkz_verteilung b where 
        b.tid_lief=sa.tid_lief  AND sa.projektartikel_xd_id = b.projektartikel_xd_id) orderQty,
         oa.ek_preis_eur price, o.PROJEKT_XD_ID projectId,
           o.erste_zweite_lief_kz cot,sa.subsys_art_nr, eksg.eksg eksg,
          o.status, oa.mrp, oa.ststz vat, o.tid,o.hier_lfd,o.bestell_status best_status,sa.miab_menge
    FROM zb_bestellung o,zb_bestellung s, zb_lief_bestellung oa, zb_bkz_verteilung sa, zb_eksg_xd eksg
     WHERE o.tid = oa.tid
     AND sa.tid_lief = o.tid
     and s.tid=sa.tid
     and o.eksg_xd_id =eksg.eksg_xd_id
     AND sa.projektartikel_xd_id = oa.projektartikel_xd_id
     AND o.lief_nr = ?
     AND o.bestell_typ in ('BBSU','RUSU')
     
    AND( o.liefer_dat >= trunc(sysdate)   )
    AND ((sa.status in ( 'ADD', 'UPD', 'PR_UPD', 'QU_UPD', 'PRE_DEL','PR_QU_UPD','DAT_UPD') and sa.bestellung_xd_id=1)
       or (o.bestell_status in ('PRE_DEL','DAT_UPD') and o.bestellung_xd_id=1))
    GROUP BY  o.bestell_typ, o.bestell_dat,o.bestell_typ, o.lager_lief_nr, o.bestell_nr, oa.art_nr, oa.var, oa.gebi_nr, oa.ek_preis_eur,oa.mrp,oa.ststz,o.status, o.tid,
      o.PROJEKT_XD_ID ,   o.erste_zweite_lief_kz ,sa.subsys_art_nr, eksg.eksg ,o.liefer_dat,o.hier_lfd,o.bestell_status,sa.miab_menge
      ,sa.tid_lief,sa.projektartikel_xd_id
      ORDER BY  o.bestell_nr, o.lager_lief_nr
    """

  def resendStocOrdsQry(ord:Long)="""
       SELECT  O.BESTELL_NR         orderNo
               , O.LIEF_NR    supplier
               , case when (nvl(o.bestellung_xd_id,0)!=2 and o.bestell_status='DAT_UPD' )
                 then  o.liefer_dat_letzt else  (o.liefer_dat) end as   deliveryDate
               , O.LAGER_LIEF_NR dcNr
               , OA.BESTELL_MENGE      Qty
               ,(case when (nvl(oa.bestellung_xd_id,0)!=2 and nvl(artikel_status,'NEW') not in ('NEW','EXP','DEL')
               and nvl(artikel_status,'NEW') in ('QU_UPD','PR_QU_UPD','UPD','PRE_DEL'))
               then nvl(OA.BESTELL_MENGE_LETZT,0) else OA.BESTELL_MENGE end) as orderQty
               , OA.EK_PREIS_EUR       ekprice
                ,(case when (nvl(oa.bestellung_xd_id,0)!=2 and nvl(artikel_status,'NEW') not in ('NEW','EXP','DEL')
                and nvl(artikel_status,'NEW') in ('PR_UPD','PR_QU_UPD','UPD','PRE_DEL'))
               then OA.EK_PREIS_EUR_LETZT else OA.EK_PREIS_EUR end) as price
               , OA.ART_NR artNr
               , OA.VAR    varNr
               , OA.GEBI_NR gebiNr
               , O.BESTELL_DAT        orderDate
               , O.TID
               , O.BESTELL_STATUS
               , OA. ARTIKEL_STATUS
               , OA.MRP mrp                              
               , OA.STSTZ vat                            
               , OA.EK_MWST 
               , OA.tid tid
               ,O.PROJEKT_XD_ID projectId
               ,O.erste_zweite_lief_kz cot
               ,O.bestell_typ ordType
               ,eksg.eksg eksg
               ,OA.subsys_art_nr
                 FROM ZB_BESTELLUNG O
                     ,ZB_LIEF_BESTELLUNG OA
                     , zb_eksg_xd                    eksg
                 WHERE O.TID            = OA.TID
                   and O.BESTELL_TYP    = 'STOC'
                   and eksg.eksg_xd_id   = O.eksg_xd_id
                   and O.lief_nr     = ?
				    """+
                      (if (ord!= -1) " and o.bestell_nr="+ord else " ") +
                   """
                    and ( (( nvl(artikel_status,'NEW') in ('EXP',  'UPD','PR_UPD', 'QU_UPD', 'DEL','PRE_DEL','PR_QU_UPD')
                     or o.bestell_status ='EXP') and  trunc(o.bestell_dat) = trunc(sysdate))
                   or ( trunc(o.liefer_dat) >= trunc(sysdate) and trunc(o.bestell_dat) < trunc(sysdate)
                        and ((nvl(oa.artikel_status,'NEW') in (  'UPD','PR_UPD', 'QU_UPD', 'DEL','PRE_DEL','PR_QU_UPD') and nvl(oa.bestellung_xd_id,0)=2 )
                                or (o.bestell_status in ('PRE_DEL','DAT_UPD','EXP') and nvl(o.bestellung_xd_id,0)=2)
                                ) )
					"""+
                      (if (ord!= -1) "or (trunc(sysdate) between trunc(o.bestell_dat) and trunc(o.liefer_dat) and nvl(artikel_status,'NEW')!='WWS') " else " ") +
                   """ 
                    or (trunc(o.liefer_dat) >= trunc(sysdate)  and nvl(oa.artikel_status,'NEW') ='ADD' and nvl(oa.bestellung_xd_id,0)=2)
                   or ( trunc(o.liefer_dat) >= trunc(sysdate) and (nvl(o.bestellung_xd_id,0)=2 or nvl(oa.bestellung_xd_id,0)=2 ))
                   ) order by O.BESTELL_NR
    """

def resendXDocOrdersQry(ord:Long) = """
    select qry.bestell_typ ordTyp, qry.bestell_dat ordDate, qry.lager_lief_nr dcNr, qry.liefer_dat, qry.bestell_nr orderNo,
       qry.art_nr artNr, qry.var, qry.gebi_nr gebiNr,
        sum(qry.orderQty) orderQty,
        qry.price price,
        qry.PROJEKT_XD_ID projectId,
        qry.erste_zweite_lief_kz cot, qry.subsys_art_nr, qry.eksg eksg,
        qry.status, qry.mrp, qry.ststz vat, qry.tid,qry.hier_lfd,qry.miab_menge
from
(SELECT distinct o.bestell_typ, o.bestell_dat,o.lager_lief_nr,
case when (nvl(o.bestellung_xd_id,0)!=2 and o.bestell_status='DAT_UPD' )
               then  o.liefer_dat_letzt else  (o.liefer_dat) end as liefer_dat, 
o.bestell_nr, oa.art_nr, oa.var, oa.gebi_nr,-- SUM (sa.akt_menge_1) Qty,
          --case when (nvl(sa.bestellung_xd_id,0)!=2 and nvl(sa.status,'NEW') not in ('NEW','EXP','DEL')
           --and nvl(sa.status,'NEW') in ('QU_UPD','PR_QU_UPD','UPD','PRE_DEL'))
             --  then  (nvl(sa.letzte_ges_menge,0)) else  (sa.akt_menge_1) end as orderQty
         (select SUM(case when (nvl(b.bestellung_xd_id,0)!=2 and nvl(b.status,'NEW') not in ('NEW','EXP','DEL')
           and nvl(b.status,'NEW') in ('QU_UPD','PR_QU_UPD','UPD','PRE_DEL') )
               then  (nvl(b.letzte_ges_menge,0))  else  (b.akt_menge_1) end )as orderQty from zb_bkz_verteilung b where 
        b.tid_lief=sa.tid_lief  AND sa.projektartikel_xd_id = b.projektartikel_xd_id) orderQty
         ,case when (nvl(sa.bestellung_xd_id,0)!=2 and nvl(sa.status,'NEW') not in ('NEW','EXP','DEL')
             and nvl(sa.status,'NEW') in ('PR_UPD','PR_QU_UPD','UPD','PRE_DEL'))
               then OA.EK_PREIS_EUR_LETZT else OA.EK_PREIS_EUR end as price
         ,o.PROJEKT_XD_ID,
           o.erste_zweite_lief_kz,sa.subsys_art_nr, eksg.eksg,
          o.status, oa.mrp, oa.ststz, o.tid,o.hier_lfd,sa.miab_menge
    FROM zb_bestellung o,zb_bestellung s, zb_lief_bestellung oa, zb_bkz_verteilung sa, zb_eksg_xd eksg
   WHERE o.tid = oa.tid
     AND sa.tid_lief = o.tid
     and s.tid=sa.tid
     and o.eksg_xd_id =eksg.eksg_xd_id
     AND sa.projektartikel_xd_id = oa.projektartikel_xd_id
     AND o.lief_nr = ?
     AND o.bestell_typ in ('BBSU','RUSU')
	 """+
    (if (ord!= -1) " and o.bestell_nr="+ord else " ") +
     """
     AND ( ( ( nvl(sa.status_export_mdls,'NEW') in ('EPR','EXP')
                and nvl(sa.status,'NEW')!= 'ADD')  
                and  trunc(o.bestell_dat) = trunc(sysdate)
              )
              or ( trunc(o.liefer_dat) >= trunc(sysdate) and trunc(o.bestell_dat) < trunc(sysdate)
                        and ((nvl(sa.status,'NEW') in (  'UPD','PR_UPD', 'QU_UPD', 'DEL','PRE_DEL','PR_QU_UPD') and nvl(sa.bestellung_xd_id,0) =2  )
                                or (o.bestell_status in ('PRE_DEL','DAT_UPD','EXP') and nvl(o.bestellung_xd_id,0)=2)
                  ) )
				  """+
                      (if (ord!= -1) "or (trunc(sysdate) between trunc(o.bestell_dat) and trunc(o.liefer_dat) and (sa.akt_menge_1>0 or nvl(sa.letzte_ges_menge,0)>0) and nvl(sa.status_export_mdls,'NEW')!='WWS') " else " ") +
                   """
              or (trunc(o.liefer_dat) >= trunc(sysdate)  and nvl(sa.status,'NEW') ='ADD' and nvl(sa.bestellung_xd_id,0)=2)
              or ( trunc(o.liefer_dat) >= trunc(sysdate) and (nvl(o.bestellung_xd_id,0)=2 or nvl(sa.bestellung_xd_id,0)=2 ))
         )                  
    ) qry
    GROUP BY  qry.bestell_typ, qry.bestell_dat, qry.lager_lief_nr, qry.liefer_dat, qry.bestell_nr,
       qry.art_nr, qry.var, qry.gebi_nr,qry.price,
        qry.PROJEKT_XD_ID,
        qry.erste_zweite_lief_kz, qry.subsys_art_nr, qry.eksg,
        qry.status, qry.mrp, qry.ststz, qry.tid, qry.hier_lfd,qry.miab_menge
      ORDER BY  qry.bestell_nr, qry.lager_lief_nr
   """

val getBbxdDsdProjs ="""
  SELECT distinct PROJEKT_XD_ID  FROM ZB_PROJEKTE_XD where kz_sortiment_typ=3 and status!='CLO'
and trunc(sysdate) between ZEITR_VON and ZEITR_BIS
"""

val checkOrder= """
  select bestell_typ ordType,bestell_status,lief_nr,liefer_dat delDay from zb_bestellung where bestell_nr=?
  """
  
}