package net.metrosystems.ufm.generalparameter.entity

import java.lang.StringBuffer
import java.sql.{ Connection, ResultSet, SQLException, Types }
import scala.annotation.serializable
import scala.collection.mutable.{ HashMap, ListBuffer }
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import java.sql.PreparedStatement

/**
 * PurchaseAreaTabPanel related Glue class
 */
@serializable
class PurchaseAreaTabGlue(userID: String) extends DBGlue[PuarchaseAreaEntity] {

  /* Is used only to get the Id, for a given PUAR, in getPUAR method */

  def defaultMapping = (rs: ResultSet) => {
    val puarEntity = PuarchaseAreaEntity(Option(rs.getInt("ID")),
      rs.getInt("PUAR"),
      false,
      false,
      false,
      false,
      false,
      rs.getInt("StockOrderPerlTime"),
      rs.getInt("CopyPeriodSupplAss"),
      rs.getInt("Quantity"),
      false,
      rs.getString("emailLOV"),
      false,
      false,
      false,
      false,
      false,
      false,
      false,
      false)
    puarEntity.mandAsstCode4Store_=(rs.getString("MAND_ASS_CODE"))
    puarEntity.splitDist_=(false)
    puarEntity.storeTour1_=(false)
    puarEntity.storeTour2_=(false)
    puarEntity.storeTour3_=(false)
    puarEntity.storeTour4_=(false)
    puarEntity.sqsReleaseMode_=(true)
    puarEntity.cfaToSg_=(false)
    puarEntity.dsdSuppWhitelist_=(false)
    puarEntity.updatePrice_=(true)
    puarEntity.sortTextCheck_=(rs.getString("sortFullText"))
    puarEntity.shrinkageStockType_=(rs.getString("shrinkageStockType"))
    puarEntity.shrinkagePriceType_=(rs.getString("shrinkagePriceType"))
    puarEntity
  }
  def getPUAR(puar: Int, con: Connection): List[PuarchaseAreaEntity] = _loadAndStayOpen(sbGetPuarQuery.toString(), List(puar), con)
  def load(id: Int) = loadAll.head
  def loadAll = loadPUAR

  /**
   * To get the list of all PUAR including cutOfftimes.
   */
  def loadAllPuar(puarID: Option[Int]): List[PuarchaseAreaEntity] = {
    var allActPuar: List[PuarchaseAreaEntity] = List()
    try {
      allActPuar = this.loadAll
      for (ele <- allActPuar) {
        ele.cutOffTimes = loadCutOffTimes(ele.puar)
      }
    } catch {
      case sqlE: Exception => {
        log.error("Load all PUARs is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Load all PUARs is failed:", e)
        throw e
      }
    } //end of try

    /* Check for null */
    if (allActPuar == null) allActPuar = List()

    return allActPuar
  } //end of loadAllPuar

  /**
   * To create a new PUAR, first it will insert to DB,
   * and fetch it as a single element in list
   */
  def createNewPUAR(entity: PuarchaseAreaEntity): List[PuarchaseAreaEntity] = {
    val con = RootApp.datasource.getConnection()

    var liResult: List[PuarchaseAreaEntity] = Nil
    try {
      /* Insert a new puar to DB */
      if (insertPurchaseArea(entity, con)) {
        /* Get the inserted puar from the DB */
        val stmnt = con.prepareStatement(sbGetPuar.toString())
        stmnt.setInt(1, entity.puar)
        val rs = stmnt.executeQuery()
        while (rs.next()) {
          val id = Option(rs.getInt("ID"))
          var puar = rs.getInt("PUAR")

          var bubpToCB = rs.getString("BUBPToCB")
          var spToMD = rs.getString("SPToMD")
          var nefValidPerDC = rs.getInt("NEFValidPerDC")
          var exclusiveDCOrStore = rs.getString("ExclusiveDCOrStore")
          var orderSchema = rs.getString("OrderScheme")

          var stockOrderPerlTime = rs.getInt("StockOrderPerlTime")
          var copyPeriodSA = rs.getInt("CopyPeriodSupplAss")
          var quantity = rs.getInt("Quantity")
          var holdMDLSExp = rs.getInt("HoldMDLSExp")
          var emailLOV = rs.getString("emailLOV ")
          var distKey = rs.getString("distKey")
          var onlyGre = rs.getString("considerOnlyGre")
          var mdlsPrice = rs.getString("mdlsPrice")
          var emailCheck = rs.getString("screen_email")
          var Faxcheck = rs.getString("screen_fax")
          var Pdfcheck = rs.getString("screen_pdf")
          var EmailDrop = rs.getString("autoExp_email")
          var FaxDrop = rs.getString("autoExp_fax")
          var PdfDrop = rs.getString("autoExp_pdf")
          var ptStatus = rs.getString("ptstatus")
          var bubpPerm = rs.getString("BUBP_Permanent")
          var mandArticle4Store = rs.getString("MAND_ASS_CODE")
          var splitDistribution = rs.getString("splitDistribution")
          var stTour1 = rs.getString("storeTour1")
          var stTour2 = rs.getString("storeTour2")
          var stTour3 = rs.getString("storeTour3")
          var stTour4 = rs.getString("storeTour4")
          var sqsRelBt= rs.getString("SqsRelease")
          var cfaToSg= rs.getString("cfa_to_sg")
          var dsdSuppWhitelist= rs.getString("dsd_supp_whitelist")
          var priceUpdateBt= rs.getString("updprice")
          var sqsBoxCapBt= rs.getString("sqsBoxCap")
          var sortFullTextBt=rs.getString("sortFullText")
          var shrinkageStockTypeBt=rs.getString("shrinkageStockType")
          var shrinkagePriceTypeBt=rs.getString("shrinkagePriceType")
          
          var _bubpToCB = false
          if (bubpToCB != null && bubpToCB.trim().equals("1")) _bubpToCB = true

          var _spToMD = false
          if (spToMD != null && spToMD.trim().equals("1")) _spToMD = true

          var _nefValidPerDC = false
          if (nefValidPerDC == 1) _nefValidPerDC = true

          var _exclusiveDCOrStore = false
          if (exclusiveDCOrStore != null && exclusiveDCOrStore.trim().equals("1")) _exclusiveDCOrStore = true

          var _orderSchema = false
          if (orderSchema != null && orderSchema.trim().equals("1")) _orderSchema = true

          var _distKey = false
          if (distKey != null && distKey.trim().equals("1")) _distKey = true

          var _onlyGre = false
          if (onlyGre != null && onlyGre.trim().equals("1")) _onlyGre = true

          var _mdlsPrice = false
          if (mdlsPrice != null && mdlsPrice.trim().equals("1")) _mdlsPrice = true

          var _emailCheck = false
          if (emailCheck != null && emailCheck.trim().equals("1")) _emailCheck = true

          var _Faxcheck = false
          if (Faxcheck != null && Faxcheck.trim().equals("1")) _Faxcheck = true

          var _Pdfcheck = false
          if (Pdfcheck != null && Pdfcheck.trim().equals("1")) _Pdfcheck = true

          var _EmailDrop = false
          if (EmailDrop != null && EmailDrop.trim().equals("1")) _EmailDrop = true

          var _FaxDrop = false
          if (FaxDrop != null && FaxDrop.trim().equals("1")) _FaxDrop = true

          var _PdfDrop = false
          if (PdfDrop != null && PdfDrop.trim().equals("1")) _PdfDrop = true

          var _ptStatus = false
          if (ptStatus != null && ptStatus.trim().equals("1")) _ptStatus = true

          var _holdMDLSExp = false
          if (holdMDLSExp == 1) _holdMDLSExp = true

          var _splitDistribution = false
          if (splitDistribution != null && splitDistribution.trim().equals("1")) _splitDistribution = true

          var _stTour1 = false
          if (stTour1 != null && stTour1.trim().equals("1")) _stTour1 = true

          var _stTour2 = false
          if (stTour2 != null && stTour2.trim().equals("1")) _stTour2 = true

          var _stTour3 = false
          if (stTour3 != null && stTour3.trim().equals("1")) _stTour3 = true

          var _stTour4 = false
          if (stTour4 != null && stTour4.trim().equals("1")) _stTour4 = true

          var _sqsRelBt = true
          if (sqsRelBt != null && sqsRelBt.trim().equals("0")) _sqsRelBt = false
          
          var _cfaToSg = false 
          if (cfaToSg != null && cfaToSg.trim().equals("1")) _sqsRelBt = true
          
          var _dsdSuppWhitelist = false
         if (dsdSuppWhitelist != null && dsdSuppWhitelist.trim().equals("1")) _dsdSuppWhitelist = true
         
         var _priceUpdateBt = true
         if (priceUpdateBt != null && priceUpdateBt.trim().equals("0")) _priceUpdateBt = false
         
         var _sqsBoxCapBt = true
         if (sqsBoxCapBt != null && sqsBoxCapBt.trim().equals("0")) _sqsBoxCapBt = false
         
        
         
         
          
          /*UFM-457*/
          var _bubpPerm = false
          if (bubpPerm != null && bubpPerm.trim().equals("1")) _bubpPerm = true

          val puarEntity = PuarchaseAreaEntity(id, puar, _bubpToCB, _spToMD, _nefValidPerDC, _exclusiveDCOrStore, _orderSchema, stockOrderPerlTime, copyPeriodSA, quantity, _holdMDLSExp, emailLOV, _onlyGre, _mdlsPrice, _emailCheck, _Faxcheck, _Pdfcheck, _EmailDrop, _FaxDrop, _PdfDrop)
          puarEntity.considerType4Display_=(_ptStatus)
          puarEntity.setDistributionKey_=(_distKey)
          puarEntity.setbubpPerm_=(_bubpPerm)
          puarEntity.mandAsstCode4Store_=(mandArticle4Store)
          puarEntity.splitDist_=(_splitDistribution)
          puarEntity.storeTour1_=(_stTour1)
          puarEntity.storeTour2_=(_stTour2)
          puarEntity.storeTour3_=(_stTour3)
          puarEntity.storeTour4_=(_stTour4)
          puarEntity.sqsReleaseMode_=(_sqsRelBt)
          puarEntity.cfaToSg_=(_cfaToSg)
          puarEntity.dsdSuppWhitelist_=(_dsdSuppWhitelist)
          puarEntity.updatePrice_=(_priceUpdateBt)
          puarEntity.sqsBoxCap_=(_sqsBoxCapBt)
          puarEntity.sortTextCheck_=(sortFullTextBt)
          puarEntity.shrinkageStockType_=(shrinkageStockTypeBt)
          puarEntity.shrinkagePriceType_=(shrinkagePriceTypeBt)
          liResult ::= puarEntity
        } //end of while

        if (rs != null) rs.close()
        /* Commit the total transaction */
      }

    } catch {
      case sqlE: SQLException => {
        log.error("createNewPUAR is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("createNewPUAR is failed:", e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try

    liResult
  } //end of loadOrderReportsParam

  /**
   * To create a new Cutoff time, first it will insert to DB,
   * and fetch it as a single element in list
   */
  def createNewCutoffTime(parent: PuarchaseAreaEntity): ListBuffer[PuarCutOffTimeEntity] = {
    val con = RootApp.datasource.getConnection()
    var liResult = new ListBuffer[PuarCutOffTimeEntity]()
    try {
      if (insertCuttOffTimes(parent, con)) {
        liResult = getCutOffTime(parent.puar, parent.cutOffTimes(0).sl, parent.cutOffTimes(0).store.get.asInstanceOf[Int], con)
        /* Commit the transaction */
      }
    } catch {
      case sqlE: SQLException => {
        log.error("createNewPUAR is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("createNewPUAR is failed:", e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try

    liResult
  } //end of createNewCutoffTime

  /**
   * To load all the PUARs without related cutoff times.
   */
  def loadPUAR(): List[PuarchaseAreaEntity] = {
    val con = RootApp.datasource.getConnection()
    var liResult: List[PuarchaseAreaEntity] = Nil
    try {
      val stmnt = con.prepareStatement(sbPuarQuery.toString())
      val rs = stmnt.executeQuery()
      while (rs.next()) {
        val id = Option(rs.getInt("ID"))
        var puar = rs.getInt("PUAR")

        var bubpToCB = rs.getString("BUBPToCB")
        var spToMD = rs.getString("SPToMD")
        var nefValidPerDC = rs.getInt("NEFValidPerDC")
        var exclusiveDCOrStore = rs.getString("ExclusiveDCOrStore")
        var orderSchema = rs.getString("OrderScheme")

        var stockOrderPerlTime = rs.getInt("StockOrderPerlTime")
        var copyPeriodSA = rs.getInt("CopyPeriodSupplAss")
        var quantity = rs.getInt("Quantity")
        var holdMDLSExp = rs.getInt("HoldMDLSExp")
        var emailLOV = rs.getString("emailLOV")
        var distKey = rs.getString("distKey")
        var onlyGre = rs.getString("considerOnlyGre")
        var type4Display = rs.getString("considerType4Display")
        var mdlsPrice = rs.getString("mdlsPrice")
        var screen_email = rs.getString("screen_email")
        var screen_fax = rs.getString("screen_fax")
        var screen_pdf = rs.getString("screen_pdf")
        var autoExp_email = rs.getString("autoExp_email")
        var autoExp_fax = rs.getString("autoExp_fax")
        var autoExp_pdf = rs.getString("autoExp_pdf")
        val artexchange_search = rs.getString("artexchange_search")
        val auto_artexchange_search = rs.getString("auto_artexchange_search")
        var price_type = rs.getString("price_type")
        var bubpPerm = rs.getString("BUBP_Permanent")
        var mandArticles4Store = rs.getString("MAND_ASS_CODE")
        var splitDistribution = rs.getString("splitDistribution")
        var stTour1 = rs.getString("storeTour1")
        var stTour2 = rs.getString("storeTour2")
        var stTour3 = rs.getString("storeTour3")
        var stTour4 = rs.getString("storeTour4")
        var sqsRelBt= rs.getString("SqsRelease")
        var cfaToSg = rs.getString("cfa_to_sg")
        var dsdSuppWhitelist = rs.getString("DSD_SUPP_WHITELIST")
        var priceUpdateBt= rs.getString("updprice")
        var sqsBoxCapBt= rs.getString("sqsBoxCap")
        var sortFullTextBt= rs.getString("sortFullText")
        var shrinkageStockTypeBt= rs.getString("shrinkageStockType")
        var shrinkagePriceTypeBt= rs.getString("shrinkagePriceType")
        var mand_type= rs.getString("MAND_TYPE")
        
        var _bubpToCB = false
        if (bubpToCB != null && bubpToCB.trim().equals("1")) _bubpToCB = true

        var _spToMD = false
        if (spToMD != null && spToMD.trim().equals("1")) _spToMD = true

        var _nefValidPerDC = false
        if (nefValidPerDC == 1) _nefValidPerDC = true

        var _exclusiveDCOrStore = false
        if (exclusiveDCOrStore != null && exclusiveDCOrStore.trim().equals("1")) _exclusiveDCOrStore = true

        var _orderSchema = false
        if (orderSchema != null && orderSchema.trim().equals("1")) _orderSchema = true

        var _distKey = false
        if (distKey != null && distKey.trim().equals("1")) _distKey = true

        var _onlyGre = false
        if (onlyGre != null && onlyGre.trim().equals("1")) _onlyGre = true

        var _type4Display = false
        if (type4Display != null && type4Display.trim().equals("1")) _type4Display = true

        var _mdlsPrice = false
        if (mdlsPrice != null && mdlsPrice.trim().equals("1")) _mdlsPrice = true

        var _screen_email = false
        if (screen_email != null && screen_email.trim().equals("1")) _screen_email = true

        var _screen_fax = false
        if (screen_fax != null && screen_fax.trim().equals("1")) _screen_fax = true

        var _screen_pdf = false
        if (screen_pdf != null && screen_pdf.trim().equals("1")) _screen_pdf = true

        var _autoExp_email = false
        if (autoExp_email != null && autoExp_email.trim().equals("1")) _autoExp_email = true

        var _autoExp_fax = false
        if (autoExp_fax != null && autoExp_fax.trim().equals("1")) _autoExp_fax = true

        var _autoExp_pdf = false
        if (autoExp_pdf != null && autoExp_pdf.trim().equals("1")) _autoExp_pdf = true

        var _holdMDLSExp = false
        if (holdMDLSExp == 1) _holdMDLSExp = true
        var _splitDistribution = false
        if (splitDistribution != null && splitDistribution.trim().equals("1")) _splitDistribution = true

        var _stTour1 = false
        if (stTour1 != null && stTour1.trim().equals("1")) _stTour1 = true

        var _stTour2 = false
        if (stTour2 != null && stTour2.trim().equals("1")) _stTour2 = true

        var _stTour3 = false
        if (stTour3 != null && stTour3.trim().equals("1")) _stTour3 = true

        var _stTour4 = false
        if (stTour4 != null && stTour4.trim().equals("1")) _stTour4 = true
        
         var _sqsRelBt = true
         if (sqsRelBt != null && sqsRelBt.trim().equals("0")) _sqsRelBt = false
         
         var _cfaToSg = false 
         if (cfaToSg != null && cfaToSg.trim().equals("1")) _cfaToSg = true
         
         var _dsdSuppWhitelist = false
         if (dsdSuppWhitelist != null && dsdSuppWhitelist.trim().equals("1")) _dsdSuppWhitelist = true
         
         var _priceUpdateBt = true
         if (priceUpdateBt != null && priceUpdateBt.trim().equals("0")) _priceUpdateBt = false
         
         var _sqsBoxCapBt = true
         if (sqsBoxCapBt != null && sqsBoxCapBt.trim().equals("0")) _sqsBoxCapBt = false
         
         
         
          
        /*UFM-457*/
        var _bubpPerm = false
        if (bubpPerm != null && bubpPerm.trim().equals("1")) _bubpPerm = true

        //liResult ::= PuarchaseAreaEntity(id, puar, _bubpToCB, _spToMD, _nefValidPerDC, _exclusiveDCOrStore, _orderSchema, stockOrderPerlTime, copyPeriodSA, quantity, _holdMDLSExp,emailLOV,_onlyGre,_emailCheck,_Faxcheck,_Pdfcheck,_EmailDrop,_FaxDrop,_PdfDrop)
        val objRef = PuarchaseAreaEntity(id, puar, _bubpToCB, _spToMD, _nefValidPerDC, _exclusiveDCOrStore, _orderSchema, stockOrderPerlTime, copyPeriodSA, quantity, _holdMDLSExp, emailLOV, _onlyGre, _mdlsPrice, _screen_email, _screen_fax, _screen_pdf, _autoExp_email, _autoExp_fax, _autoExp_pdf)
        objRef.isSelect_=(price_type)
        objRef.articleExchangeSearchTyp_=(artexchange_search)
        objRef.autoArticleExchangeSearchType_=(auto_artexchange_search)
        objRef.considerType4Display_=(_type4Display)
        objRef.setDistributionKey_=(_distKey)
        objRef.setbubpPerm_=(_bubpPerm)
        objRef.mandAsstCode4Store_=(mandArticles4Store)
        objRef.splitDist_=(_splitDistribution)
        objRef.storeTour1_=(_stTour1)
        objRef.storeTour2_=(_stTour2)
        objRef.storeTour3_=(_stTour3)
        objRef.storeTour4_=(_stTour4)
        objRef.sqsReleaseMode_=(_sqsRelBt)
        objRef.cfaToSg_=(_cfaToSg)
        objRef.dsdSuppWhitelist_=(_dsdSuppWhitelist)
        objRef.updatePrice_=(_priceUpdateBt)
        objRef.sqsBoxCap_=(_sqsBoxCapBt)
        objRef.sortTextCheck_=(sortFullTextBt)
        objRef.shrinkageStockType_=(shrinkageStockTypeBt)
        objRef.shrinkagePriceType_=(shrinkagePriceTypeBt)
        objRef.mand4StoreType_=(mand_type)
        liResult ::= objRef
      } //end of while

      if (rs != null) rs.close()
      /* Commit the transaction */

    } catch {
      case sqlE: SQLException => {
        log.error("Load PUAR is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Load PUAR is failed:", e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try

    liResult
  } //end of loadOrderReportsParam

  /**
   * To get the list of cutOff times based on the given PurchaseArea(ID).
   */
  def getCutOffTime(puar: Int, sl: Int, store: Int, con: Connection): ListBuffer[PuarCutOffTimeEntity] = {
    var cutOffTimes: ListBuffer[PuarCutOffTimeEntity] = new ListBuffer
    try {
      val pstmnt = con.prepareStatement(sbGetCutofftime)
      pstmnt.setInt(1, puar)
      pstmnt.setInt(2, sl)
      pstmnt.setInt(3, store)
      val rs = pstmnt.executeQuery()
      while (rs.next()) {
        cutOffTimes += (PuarCutOffTimeEntity(Option(rs.getInt("CFT_ID")), rs.getInt("SL"), Option(rs.getInt("STORE")), rs.getString("CUT_OFF_TIME_1"), Option(rs.getString("CUT_OFF_TIME_2")),
          Option(rs.getString("self_service_start_time")), Option(rs.getString("self_service_end_time")), rs.getBoolean("self_service_enabled"), Option(rs.getString("stock_deallocation_start_time")), Option(rs.getString("stock_deallocation_end_time")), Option(rs.getString("PORT1")), Option(rs.getString("PORT2"))))
      } //end of while
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getCutOffTime for a given puar, sl, store[" + puar + ", " + sl + ", " + store + "] is failed:", sqlE)
        log.error("  Query(sl entry):" + sbForSLEntry)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getCutOffTime for a given puar, sl, store[" + puar + ", " + sl + ", " + store + "] is failed:", e)
        log.error("  Query:" + sbGetCutofftime)
        throw e
      }
    } finally {
      /* Nothing to do */
    } //end of try		

    return cutOffTimes
  } //end of getCutOffTime 

  /**
   * To get the list of cutOff times based on the given PurchaseArea(ID).
   */
  def loadCutOffTimes(puarID: Int): ListBuffer[PuarCutOffTimeEntity] = {
    var cutOffTimes: ListBuffer[PuarCutOffTimeEntity] = new ListBuffer
    val con = RootApp.datasource.getConnection()
    try {

      val pstmnt1 = con.prepareStatement(sbForSLEntry)
      pstmnt1.setInt(1, puarID)
      val rs1 = pstmnt1.executeQuery()
      while (rs1.next()) {
        cutOffTimes += (PuarCutOffTimeEntity(Option(rs1.getInt("CFT_ID")), rs1.getInt("SL"), Option(null), rs1.getString("CUT_OFF_TIME_1"), Option(rs1.getString("CUT_OFF_TIME_2")),
          Option(rs1.getString("self_service_start_time")), Option(rs1.getString("self_service_end_time")), rs1.getBoolean("self_service_enabled"), Option(rs1.getString("stock_deallocation_start_time")), Option(rs1.getString("stock_deallocation_end_time")), Option(rs1.getString("PORT1")), Option(rs1.getString("PORT2")), false))
      } //end of while

      if (rs1 != null) rs1.close()

      val pstmnt2 = con.prepareStatement(sbForStoreExceptions)
      pstmnt2.setInt(1, puarID)
      val rs2 = pstmnt2.executeQuery()
      while (rs2.next()) {
        cutOffTimes += (PuarCutOffTimeEntity(Option(rs2.getInt("CFT_ID")), rs2.getInt("SL"), Option(rs2.getInt("STORE")), rs2.getString("CUT_OFF_TIME_1"), Option(rs2.getString("CUT_OFF_TIME_2")),
          Option(rs2.getString("self_service_start_time")), Option(rs2.getString("self_service_end_time")), rs2.getBoolean("self_service_enabled"), Option(rs2.getString("stock_deallocation_start_time")), Option(rs2.getString("stock_deallocation_end_time")), Option(rs2.getString("PORT1")), Option(rs2.getString("PORT2"))))
      } //end of while	

      if (rs2 != null) rs2.close()
      /* Commit the transaction */

    } catch {
      case sqlE: SQLException => {
        log.error("Load cutoff times for a given puar ID [" + puarID + "] is failed:", sqlE)
        log.error("  Query(store exceptions):" + sbForStoreExceptions)
        log.error("  Query(sl entry):" + sbForSLEntry)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Load cutoff times for a given puar ID [" + puarID + "] is failed:", e)
        log.error("  Query(store exceptions):" + sbForStoreExceptions)
        log.error("  Query(sl entry):" + sbForSLEntry)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try		

    return cutOffTimes
  } //en of loadCutOffTimes 

  def save(entity: PuarchaseAreaEntity) = _save("", Nil)

  def update(entity: PuarchaseAreaEntity) = {}

  /**
   * To get the sales line id by giving sales line number.
   */
  def getSLID(slNo: Int): Int = {
    var isSaved = false
    var result: Int = -1
    val con = RootApp.datasource.getConnection()
    try {
      val pstmt = con.prepareStatement(sbForRT_VL2AndZB_VL)
      pstmt.setInt(1, slNo)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("VL_ID")
      } //end of while			
      if (rs != null) rs.close()
      /* Commit the transaction */

    } catch {
      case sqlE: SQLException => {
        log.error("Getting the sales line id by giving sales line number failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting the sales line id by giving sales line number failed:", e)
        throw e
      }
    } finally {
      log.info("For a given salesline number:" + slNo + " The salesline Id is:" + result)
      if (con != null) con.close()
    } //end of try

    result
  } //end of SLID

  /**
   * To insert a new record of PUAR to DB
   */
  def insertPurchaseArea(parent: PuarchaseAreaEntity, con: Connection): Boolean = {
    var result = false
    var insertQuery: String = ""
    try {
      insertQuery = getPUARInsertQuery(parent).toString()

      log.info(insertQuery)
      val pstmt = con.prepareStatement(insertQuery)
      pstmt.execute()

      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Save PUAR is failed: Query:" + insertQuery, sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Save PUAR is failed: Query:" + insertQuery, e)
        throw e
      }
    } finally {
      log.error("Save PUAR:" + parent.puar + " status:" + result)
    } //end of try

    result
  } //end of saveCuttOffTimes

  /**
   * To update the given PUAR to DB
   */
  def updatePurchaseArea(parent: PuarchaseAreaEntity, con: Connection): Boolean = {
    var result = false
    try {
      val updateQuery = sbUpdatePuarQuery
      val pstmt = con.prepareStatement(updateQuery)

      pstmt.setString(1, if (parent.excluDCStore) "1" else "0")
      pstmt.setString(2, if (parent.bubpToCB) "1" else "0")
      pstmt.setString(3, if (parent.spToMD) "1" else "0")
      pstmt.setString(4, if (parent.nfpValidForDC) "1" else "0")
      pstmt.setString(5, if (parent.orderSchema) "1" else "0")

      pstmt.setInt(6, parent.stockOrderPerlTime) //vorbest_tage_vor_projektstart
      pstmt.setInt(7, parent.copyPeriodSupplier) //zeitraum_kopie_prod_zuord
      pstmt.setInt(8, parent.quantityValues) //kz_auto_mengen_uebern			
      pstmt.setInt(9, if (parent.holdMdlsExp) 1 else 0)
      pstmt.setString(10, userID)
      pstmt.setInt(11, if (parent.considerOnlyGre) 1 else 0)
      pstmt.setInt(12, if (parent.mdlsPrice) 1 else 0)
      pstmt.setString(13, parent.emailLOV)
      pstmt.setString(14, if (parent.EmailCheck) "1" else "0")
      pstmt.setString(15, if (parent.FaxCheck) "1" else "0")
      pstmt.setString(16, if (parent.PdfCheck) "1" else "0")
      pstmt.setString(17, if (parent.emailDrop) "1" else "0")
      pstmt.setString(18, if (parent.FaxDrop) "1" else "0")
      pstmt.setString(19, if (parent.PdfDrop) "1" else "0")
      pstmt.setString(20, parent.isSelect)
      pstmt.setInt(21, if (parent.considerType4Display) 1 else 0)
      pstmt.setInt(22, if (parent.getDistributionKey) 1 else 0)
      pstmt.setInt(23, if (parent.getbubpPerm) 1 else 0)
      pstmt.setString(24, parent.articleExchangeSearchTyp)
      pstmt.setString(25, if (parent.mandAsstCode4Store != null && !parent.mandAsstCode4Store.equals("")) parent.mandAsstCode4Store.split(",").map { x => x.toUpperCase() }.mkString(",") else "")
      pstmt.setString(26, parent.autoArticleExchangeSearchTyp)
      pstmt.setString(27, if (parent.splitDist) "1" else "0")
      pstmt.setString(28, if (parent.storeTour1) "1" else "0")
      pstmt.setString(29, if (parent.storeTour2) "1" else "0")
      pstmt.setString(30, if (parent.storeTour3) "1" else "0")
      pstmt.setString(31, if (parent.storeTour4) "1" else "0")
      pstmt.setString(32, if(parent.sqsReleaseMode) "1" else "0")
      pstmt.setString(33, if(parent.cfaToSg) "1" else "0")
      pstmt.setString(34, if(parent.dsdSuppWhitelist) "1" else "0")  
      pstmt.setString(35, if(parent.updatePrice) "1" else "0")
      pstmt.setString(36, if(parent.sqsBoxCap) "1" else "0")
      pstmt.setString(37, if (parent.sortTextCheck != null && !parent.sortTextCheck.equals("")) parent.sortTextCheck.split("-").map { x => x.toUpperCase() }.mkString("-") else "")      
      pstmt.setString(38, if (parent.shrinkageStockType != null && !parent.shrinkageStockType.equals("")) parent.shrinkageStockType.split(",").mkString(",") else "")
      pstmt.setString(39, if (parent.shrinkagePriceType != null && !parent.shrinkagePriceType.equals("")) parent.shrinkagePriceType.split(",").mkString(",") else "")
      pstmt.setString(40, parent.mand4StoreType)
      pstmt.setInt(41, parent._id.get)

      pstmt.executeUpdate()

      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Update PUAR is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Update PUAR is failed:", e)
        throw e
      }
    } finally {
      log.info("Update PUAR:" + parent.puar + " status:" + result)
    } //end of try

    return result
  } //updatePurchaseArea

  /**
   * To delete the given PUAR in DB
   * @return true if operation is success, false otherwise
   */
  def deletePurchaseArea(parentId: Int, con: Connection): Boolean = {
    var result = false
    log.info(" Delete request for PUAR ID:" + parentId)
    try {
      var updateStmt = "DELETE FROM ZB_EKSG_XD WHERE EKSG_XD_ID = ?"
      val pstmt = con.prepareStatement(updateStmt)

      pstmt.setInt(1, parentId)
      result = pstmt.execute()

      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Delete PUAR is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Delete PUAR is failed:", e)
        throw e
      }
    } finally {
      log.info("Delete PUAR ID:" + parentId + " status:" + result)
    } //end of try

    result
  } //end of deletePurchaseArea
  /**Get checkPuarLevelPortTime by using puar */
  def checkPuarLevelCotTime(puar: Int) = {
    val con = RootApp.datasource.getConnection()
    val puarCot2Time = "select a.best_ende_zeit2 as cot2,b.eksg as pur from zb_eksg_best_ende_xd  a,zb_eksg_xd  b where a.eksg_xd_id= b.eksg_xd_id and  a.hier_lfd_markt is null and b.eksg=?"
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var COT2 = ""
    try {
      pStmt = con.prepareStatement(puarCot2Time)
      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        COT2 = rs.getString("cot2")

      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("checkPuarLevelCotTime() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("checkPuarLevelCotTime() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    COT2
  } //end of checkPuarLevelPortTime

  /**
   * To save the cutoff times for a given PuarchaseAreaEntity
   */
  def insertCuttOffTimes(parent: PuarchaseAreaEntity, con: Connection): Boolean = {
    var result = false
    try {
      var parentID = parent._id
      /* Get ID from DB, parent is saved before the chaild is inserted.*/
      if (parentID == null) parentID = getPUAR(parent.puar, con).head._id
      var slcot2 = checkPuarLevelCotTime(parent.puar)
      val chailds = parent.cutOffTimes

      (chailds == null || chailds.size <= 0) match {
        case true => result = true
        case false => {
          val pstmt = con.prepareStatement(sbSaveCutOffTimes)
          var noOfUpdatedRec = 0

          var noOfRecUpd = 0
          for (chaild <- chailds) {
            if (chaild.getChangeType == StateChangeType.ADD) {
              pstmt.setInt(1, getSLID(chaild.sl))
              chaild.store match {
                case Some(i: Int) => pstmt.setInt(2, i)
                case Some(i: Any) => pstmt.setInt(2, i.asInstanceOf[Int])
                case None         => pstmt.setNull(2, Types.NULL)
              }

              pstmt.setString(3, chaild.cutOffTime1)

              if (chaild.store == None) {
                if (chaild.cutOffTime2 != None && chaild.cutOffTime2 != null) {
                  pstmt.setString(4, chaild.cutOffTime2.get.toString)
                } else {
                  pstmt.setString(4, chaild.cutOffTime1)
                }
              } else if (chaild.cutOffTime2 != None && chaild.cutOffTime2 != null) {
                pstmt.setString(4, chaild.cutOffTime2.get.toString)
              } else {
                if (slcot2 != null && slcot2 != None && chaild.cutOffTime1 < slcot2)
                  pstmt.setString(4, slcot2)

                else
                  pstmt.setString(4, chaild.cutOffTime1)
              }
              pstmt.setInt(5, parentID.get)

              if (chaild.selfServiceStartTime != None && chaild.selfServiceStartTime != null) {
                pstmt.setString(6, chaild.selfServiceStartTime.get.toString)
              } else {
                pstmt.setString(6, "")
              }
              if (chaild.selfServiceEndTime != None && chaild.selfServiceEndTime != null) {
                pstmt.setString(7, chaild.selfServiceEndTime.get.toString)
              } else {
                pstmt.setString(7, "")
              }
              pstmt.setBoolean(8, chaild.selfServiceEnabledStore)

              if (chaild.stockdeallocationForCOT1 != None && chaild.stockdeallocationForCOT1 != null) {
                pstmt.setString(9, chaild.stockdeallocationForCOT1.get.toString)
              } else {
                pstmt.setString(9, "")
              }

              if (chaild.stockdeallocationForCOT2PRED != None && chaild.stockdeallocationForCOT2PRED != null) {
                pstmt.setString(10, chaild.stockdeallocationForCOT2PRED.get.toString)
              } else {
                pstmt.setString(10, "")
              }
              pstmt.execute()
            } //end of add change type check.
          } //end of for.			

          result = true
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("Save cutofftimes is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Save cutofftimes is failed:", e)
        throw e
      }
    } finally {
      log.info("Save cutofftimes for puar" + parent.puar + " status:" + result)
    } //end of try

    result
  } //end of saveCuttOffTimes

  /**
   * To update the cutoff times of a given PUAR
   * @return true - if operation is success, false otherwise.
   */
  def updateCutOffTimes(parent: PuarchaseAreaEntity, con: Connection): Boolean = {
    var result = false
    try {

      var updateStmt = "UPDATE ZB_EKSG_BEST_ENDE_XD SET BEST_ENDE_ZEIT1 = ? , BEST_ENDE_ZEIT2 = ? , SSS_START = ?, SSS_END = ?,  SSS_ALLOWED = ? , STK_DEALLOW_START= ? , STK_DEALLOW_END = ?, PORT1=?,PORT2=? WHERE eksg_best_ende_xd_id = ? "
      val pstmt = con.prepareStatement(updateStmt)
      var noOfRecUpd = 0
      var slcot2 = checkPuarLevelCotTime(parent.puar)

      for (chaild <- parent.cutOffTimes) {
        if (chaild.getChangeType == StateChangeType.UPDATE) {
          pstmt.setString(1, chaild.cutOffTime1)
          if (chaild.store == None) {
            if (chaild.cutOffTime2 != None && chaild.cutOffTime2 != null) {
              pstmt.setString(2, chaild.cutOffTime2.get.toString)
            } else {
              pstmt.setString(2, chaild.cutOffTime1)
            }
          } else {
            if (chaild.cutOffTime2 != None && chaild.cutOffTime2 != null) {
              pstmt.setString(2, chaild.cutOffTime2.get.toString)
            } else {
              if (slcot2 != null && chaild.cutOffTime1 < slcot2)
                pstmt.setString(2, slcot2)
              else
                pstmt.setString(2, chaild.cutOffTime1)
            }
          }

          if (chaild.selfServiceStartTime != None && chaild.selfServiceStartTime != null) {
            pstmt.setString(3, chaild.selfServiceStartTime.get.toString)
          } else {
            pstmt.setString(3, "")
          }
          if (chaild.selfServiceEndTime != None && chaild.selfServiceEndTime != null) {
            pstmt.setString(4, chaild.selfServiceEndTime.get.toString)
          } else {
            pstmt.setString(4, "")
          }
          pstmt.setBoolean(5, chaild.selfServiceEnabledStore)
          if (chaild.stockdeallocationForCOT1 != None && chaild.stockdeallocationForCOT1 != null) {
            pstmt.setString(6, chaild.stockdeallocationForCOT1.get.toString)
          } else {
            pstmt.setString(6, "")
          }
          if (chaild.stockdeallocationForCOT2PRED != None && chaild.stockdeallocationForCOT2PRED != null) {
            pstmt.setString(7, chaild.stockdeallocationForCOT2PRED.get.toString)

          } else {
            pstmt.setString(7, "")
          }
          if (chaild.port1 != None && chaild.port1 != null) {
            pstmt.setString(8, chaild.port1.get.toString)

          } else {
            pstmt.setString(8, "")
          }

          if (chaild.port2 != None && chaild.port2 != null) {
            pstmt.setString(9, chaild.port2.get.toString)

          } else {
            pstmt.setString(9, "")
          }

          chaild.id match {
            case Some(i: Int) => pstmt.setInt(10, i)
            case i: Integer   => pstmt.setInt(10, i)
            case None         => pstmt.setNull(10, Types.NULL)
            case _            => pstmt.setNull(10, Types.NULL)
          }
          pstmt.executeUpdate()
        } //end of update change type check.
      } //end of for.		

      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Update cutofftimes is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Update cutofftimes is failed:", e)
        throw e
      }
    } finally {
      log.info("Update cutofftimes for puar" + parent.puar + " status:" + result)
    } //end of try

    result
  } //end of updateCutOffTimes

  /**
   * To delete the given cutoff times
   * @return true - if operation is success, false otherwise.
   */
  def deleteCutOffTimes(liCutOffTimeId: ListBuffer[Int], con: Connection): Boolean = {
    var result = false
    try {
      var updateStmt = "DELETE FROM ZB_EKSG_BEST_ENDE_XD WHERE eksg_best_ende_xd_id = ? "
      val pstmt = con.prepareStatement(updateStmt)

      for (chaildId <- liCutOffTimeId) {
        /* Note: -1 is used to identify the parent deleted status */
        if (chaildId != -1) {
          pstmt.setInt(1, chaildId)
          result = pstmt.execute()
        } //end of status check.
      } //end of for.			

      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Delete cutofftimes is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Delete cutofftimes is failed:", e)
        throw e
      }
    } finally {
      log.info("Delete cutofftimes" + liCutOffTimeId + " Status:" + result)
    } //end of try

    result
  } //end of updateCutOffTimes  

  /**
   * To load all all the PUARs which need to be loaded it initialization of UI
   */
  def loadPUARInitialValues(): ListBuffer[Int] = {
    val con = RootApp.datasource.getConnection()
    var liResult: ListBuffer[Int] = new ListBuffer()
    try {
      val stmnt = con.prepareStatement(sbPuarIniValQuery)
      val rs = stmnt.executeQuery()
      while (rs.next()) {
        var puar = rs.getInt("EKSG")
        liResult.append(puar)
      } //end of while

      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Load PUAR initial values failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Load PUAR initial values failed:", e)
        throw e
      }
    } finally {
      log.info("Loaded PUAR initial values")
      if (con != null) con.close()
    } //end of try

    liResult
  } //end of loadOrderReportsParam

  /**
   * To Delete/Update/Delete the given list of PUARs including CutOffTimes based on the given state change type
   */
  def doSync(liPuar: ListBuffer[PuarchaseAreaEntity], delMap: HashMap[Int, ListBuffer[Int]]): Boolean = {
    var isSuccess = false

    val con = RootApp.datasource.getConnection()
    try {
      /* To maintain a single transation */
      con.setAutoCommit(false);
      val keysIter: Iterator[Int] = delMap.keysIterator
      while (keysIter.hasNext) {
        val puarId = keysIter.next()
        var liChaildIds = delMap.get(puarId).get
        val isPuarDel = liChaildIds.contains(-1)

        /* Delete the cutoff times (chailds) first */
        deleteCutOffTimes(liChaildIds, con)

        /* If -1 is exists in the list, 
				 * delete the PUAR - parent also */
        if (isPuarDel) deletePurchaseArea(puarId, con)
      } //end of while for delete operation.

      for (ele <- liPuar) {
        val changeType = ele.getChangeType

        /* do sync parent/puar entity */
        changeType match {
          case StateChangeType.DELETE => { /* Delete operation is already done */ }
          case StateChangeType.UPDATE => { updatePurchaseArea(ele, con) }
          case StateChangeType.ADD    => { insertPurchaseArea(ele, con) }
          case _                      => log.debug("Nothing to do any sync operation with this change type:" + changeType)
        } //end of match case

        /* do sync chaild/cutoff time entity */
        if (ele.isChaildUpdated()) updateCutOffTimes(ele, con)
        if (ele.isChaildAdded()) insertCuttOffTimes(ele, con)
      } //end of parent loop

      /* Commit the total transaction */
      con.commit()
      isSuccess = true
    } catch {
      case e: Exception => {
        isSuccess = false
        log.error("Data sync operation of PUAR is failed:", e)
        con.rollback()
        throw e
      }
    } finally {
      //do finally operations
      if (con != null) con.close()
    } //end of try

    isSuccess
  } //end of doSave

  /**
   * To get the sales line id by giving sales line number.
   */
  def getAllQuantityValues(): ListBuffer[scala.Int] = {
    var isSaved = false
    var result = new ListBuffer[scala.Int]()
    val con = RootApp.datasource.getConnection()
    try {
      val pstmt = con.prepareStatement("select kz_auto_mengen_uebern as Quantity from ZB_EKSG_XD order by  eksg desc")

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result.append(rs.getInt("Quantity"))
      } //end of while			
      if (rs != null) rs.close()

      /* Commit the total transaction */

    } catch {
      case sqlE: SQLException => {
        log.error("Getting the quantity values is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting the quantity values is failed:", e)
        throw e
      }
    } finally {
      log.info("The number of taken quantities are:" + result.size)
      log.debug("The total quantity list:" + result.size)
      if (con != null) con.close()
    } //end of try

    result
  } //end of SLID

  /* Qury to fetch the list of all PUARs*/
  var sbPuarQuery = """ 
select eksg_xd_id as ID, eksg as PUAR,   
      kz_ek_preis_pflege as BUBPToCB,  
      kz_vk_preis_markt_pflege as SPToMD,  
      kz_misch_ek_preis_lager as NEFValidPerDC,  
      kz_bkz as ExclusiveDCOrStore,  
      kz_best_schema as OrderScheme,  
      vorbest_tage_vor_projektstart as StockOrderPerlTime,  
      zeitraum_kopie_prod_zuord as CopyPeriodSupplAss,  
      kz_auto_mengen_uebern as Quantity, 
      HOLD_MDLS_EXP as holdMDLSExp,
      EMAIL_NAME as emailLOV,
      DIST_KEY as distKey,
      CONSIDER_ONLYGRE as considerOnlyGre,
       MDLS_PRICE as mdlsPrice,
      SCREEN_EMAIL as screen_email,
      SCREEN_FAX as screen_fax,
      SCREEN_PDF as screen_pdf,
      AUTOEXP_EMAIL as autoExp_email,
      AUTOEXP_FAX  as autoExp_fax,
      AUTOEXP_PDF as autoExp_pdf,
      NVL(ARTEXCHANGE_SEARCH, 'DESC') as artexchange_search,
      NVL(AUTO_ARTEXCHANGE_SEARCH, 'NO') as auto_artexchange_search,
      NVL(PRICE_TYPE,'BUBP') as price_type,
      PT_STATUS as considerType4Display,
      PERM_PREIS_KZ as BUBP_Permanent,
      MAND_CODE as MAND_ASS_CODE,
	  SPT_DIST_KZ as splitDistribution,
      STORE_TOUR1 as storeTour1,
      STORE_TOUR2 as storeTour2,
      STORE_TOUR3 as storeTour3,
      STORE_TOUR4 as storeTour4,
      SQS_RELEASE as SqsRelease,
      CFA_TO_SG   as cfa_to_sg,
      DSD_SUPP_WHITELIST   as dsd_supp_whitelist,
      UPD_PRICE as updprice,
      SQS_BOX_CAP as sqsBoxCap,
      STOC_FULLTEXT as sortFullText,
      SHRINKAGE_STOC_CORR_TYP as shrinkageStockType,
      SHRINKAGE_PRICE_CORR_TYP as shrinkagePriceType,
      NVL(MAND_TYPE, 'ASSCD') as MAND_TYPE
  from ZB_EKSG_XD  
  order by  eksg desc  
 
"""

  /* To get the puar for a given eksg, it will return only one entity.*/
  var sbGetPuar = """
select eksg_xd_id as ID, eksg as PUAR,   
      kz_ek_preis_pflege as BUBPToCB,  
      kz_vk_preis_markt_pflege as SPToMD,  
      kz_misch_ek_preis_lager as NEFValidPerDC,  
      kz_bkz as ExclusiveDCOrStore,  
      kz_best_schema as OrderScheme,  
      vorbest_tage_vor_projektstart as StockOrderPerlTime,  
      zeitraum_kopie_prod_zuord as CopyPeriodSupplAss,  
      kz_auto_mengen_uebern as Quantity, 
      HOLD_MDLS_EXP as HoldMDLSExp,
      EMAIL_NAME as emailLOV,
      DIST_KEY as distKey,
      CONSIDER_ONLYGRE as considerOnlyGre,
 	  PT_STATUS as ptstatus,
      MDLS_PRICE as mdlsPrice,
       SCREEN_EMAIL as screen_email,
      SCREEN_FAX as screen_fax,
      SCREEN_PDF as screen_pdf,
      AUTOEXP_EMAIL as autoExp_email,
      AUTOEXP_FAX  as autoExp_fax,
      AUTOEXP_PDF as autoExp_pdf,
      PERM_PREIS_KZ as BUBP_Permanent,
      MAND_CODE as MAND_ASS_CODE,
      SPT_DIST_KZ as splitDistribution,
      STORE_TOUR1 as storeTour1,
      STORE_TOUR2 as storeTour2,
      STORE_TOUR3 as storeTour3,
      STORE_TOUR4 as storeTour4,
      SQS_RELEASE as SqsRelease,
      CFA_TO_SG   as cfa_to_sg
      DSD_SUPP_WHITELIST as dsd_supp_whitelist,
      UPD_PRICE as updprice,
      SQS_BOX_CAP as sqsBoxCap,
      STOC_FULLTEXT as sortFullText,
      SHRINKAGE_STOC_CORR_TYP as shrinkageStockType,
      SHRINKAGE_PRICE_CORR_TYP as shrinkagePriceType
  from ZB_EKSG_XD 
  where eksg = ? 
  order by  eksg desc
"""

  /* Query to get the cutoff times with store exceptions */
  var sbForStoreExceptions = """
select distinct SalesLine.vl as SL, Store.bkz as STORE,  PuarSLCutOffTimes.best_ende_zeit1 as CUT_OFF_TIME_1, 
		  PuarSLCutOffTimes.best_ende_zeit2 as CUT_OFF_TIME_2,  PuarSLCutOffTimes.VL_ID as SL_ID, PuarSLCutOffTimes.EKSG_BEST_ENDE_XD_ID as CFT_ID,
	  	  PuarSLCutOffTimes.SSS_START as self_service_start_time, PuarSLCutOffTimes.SSS_END as self_service_end_time, 
	  	  PuarSLCutOffTimes.SSS_ALLOWED as self_service_enabled ,PuarSLCutOffTimes.STK_DEALLOW_START as stock_deallocation_start_time,PuarSLCutOffTimes.STK_DEALLOW_END as stock_deallocation_end_time	,PuarSLCutOffTimes.PORT1 as port1,PuarSLCutOffTimes.PORT2 as port2
from  ZB_EKSG_BEST_ENDE_XD PuarSLCutOffTimes  
	 inner join 
		  ZB_EKSG_XD PurchaseArea on PuarSLCutOffTimes.EKSG_XD_ID=PurchaseArea.EKSG_XD_ID  
	 inner join 
		  ZB_VL DBSalesLine on PuarSLCutOffTimes.VL_ID = DBSalesLine.VL_ID, 
		  ( SELECT VL, VL as VL_PK, GUELTIG_AB, GUELTIG_AB as GUELTIG_AB_PK, GUELTIG_BIS, HIER_LFD, 
		  VL_BEZ, KZ_WWS, KZ_APPLIKATION, ERST_DAT, LETZ_AEND_DAT, ERST_PERS_NR, AEND_PERS_NR, LAND_SL, SPRACH_KZ    
		  FROM RT_VL2  WHERE  KZ_WWS != 899 ) SalesLine, 
		  ( SELECT  *  FROM  zb_rt_bkz2_view  WHERE 
		  trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis  
		  AND NVL(kz_schliessung,0) =  0  
		  AND NVL(kz_bkz_art,0) = 0  
		  AND bkz != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE',555 )  ) Store  
	where 
		  PurchaseArea.eksg = ?  
		  and DBSalesLine.hier_lfd=SalesLine.hier_lfd  
		  and (trunc(sysdate) between SalesLine.gueltig_ab and SalesLine.gueltig_bis)  
		  and Store.HIER_LFD=PuarSLCutOffTimes.hier_lfd_markt  
		  and (trunc(sysdate) between Store.gueltig_ab and Store.gueltig_bis) order by Store.bkz 
"""

  /* Query to get the cutoff times with SL entry */
  var sbForSLEntry = """
select distinct SalesLine.vl as SL, PuarSLCutOffTimes.best_ende_zeit1 as CUT_OFF_TIME_1,
  	PuarSLCutOffTimes.best_ende_zeit2 as CUT_OFF_TIME_2, PuarSLCutOffTimes.VL_ID as SL_ID, PuarSLCutOffTimes.EKSG_BEST_ENDE_XD_ID as CFT_ID,
    PuarSLCutOffTimes.SSS_START as self_service_start_time, PuarSLCutOffTimes.SSS_END as self_service_end_time, 
    PuarSLCutOffTimes.SSS_ALLOWED as self_service_enabled,PuarSLCutOffTimes.STK_DEALLOW_START as stock_deallocation_start_time,
    PuarSLCutOffTimes.STK_DEALLOW_END as stock_deallocation_end_time,PuarSLCutOffTimes.PORT1 as port1,PuarSLCutOffTimes.PORT2 as port2
  from ZB_EKSG_BEST_ENDE_XD PuarSLCutOffTimes 
  	inner join 
  	ZB_EKSG_XD PurchaseArea on PuarSLCutOffTimes.EKSG_XD_ID=PurchaseArea.EKSG_XD_ID 
  	inner join 
  	ZB_VL DBSalesLine on PuarSLCutOffTimes.VL_ID=DBSalesLine.VL_ID, 
  	(  SELECT VL, VL as VL_PK, GUELTIG_AB, GUELTIG_AB as GUELTIG_AB_PK, GUELTIG_BIS, 
  	HIER_LFD, VL_BEZ, KZ_WWS, KZ_APPLIKATION, ERST_DAT, LETZ_AEND_DAT, ERST_PERS_NR, 
  	AEND_PERS_NR, LAND_SL, SPRACH_KZ 
  	FROM  RT_VL2 WHERE  KZ_WWS != 899 ) SalesLine
  	where PurchaseArea.eksg = ?  
  	and DBSalesLine.hier_lfd=SalesLine.hier_lfd
  	and (trunc(sysdate) between SalesLine.gueltig_ab and SalesLine.gueltig_bis)
  	and (PuarSLCutOffTimes.hier_lfd_markt is null)   
"""

  /* Query to get the sales line id by giving the sales line number */
  var sbForRT_VL2AndZB_VL = """
SELECT RT_VL2.vl, ZB_VL.* 
  FROM ZB_VL, RT_VL2  
  WHERE VL = ? AND ZB_VL.hier_lfd = RT_VL2.hier_lfd AND sysdate BETWEEN RT_VL2.gueltig_ab AND RT_VL2.gueltig_bis 
  order by 1 
"""

  /* Query to save the cutoff times */
  var sbSaveCutOffTimes = """ 
INSERT INTO ZB_EKSG_BEST_ENDE_XD  (EKSG_BEST_ENDE_XD_ID, VL_ID, HIER_LFD_MARKT, BEST_ENDE_ZEIT1, BEST_ENDE_ZEIT2, EKSG_XD_ID, 
		  ERST_PERS_NR, ERST_DAT, AEND_PERS_NR, LETZ_AEND_DAT, SSS_START, SSS_END, SSS_ALLOWED,STK_DEALLOW_START,STK_DEALLOW_END) VALUES 
		  (HAZ_SEQ01.nextval, ? , ( SELECT hier_lfd FROM zb_rt_bkz2_view WHERE trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis   
		                             AND NVL(kz_schliessung, 0) = 0 AND NVL(kz_bkz_art, 0) = 0 AND bkz = ? )  
		       , ? , ?, ?, 'UFMADMIN', sysdate, 'UFMADMIN', sysdate, ?, ?, ?, ?, ?)
""".replaceAll("UFMADMIN", userID)

  /* Query to update the cutoff times */
  var sbUpdatePuarQuery = """ 
UPDATE ZB_EKSG_XD SET 
       kz_bkz                        = ?  
      ,kz_ek_preis_pflege            = ?  
      ,kz_vk_preis_markt_pflege      = ?  
      ,kz_misch_ek_preis_lager       = ?  
      ,kz_best_schema                = ?  
      
      ,vorbest_tage_vor_projektstart = ?   
      ,zeitraum_kopie_prod_zuord     = ? 
      ,kz_auto_mengen_uebern         = ?                                 
        ,HOLD_MDLS_EXP           = ? 
      ,aend_pers_nr         = ?
      ,CONSIDER_ONLYGRE    = ?
      ,MDLS_PRICE  =  ?
      ,EMAIL_NAME           = ?
      ,SCREEN_EMAIL         =?
      ,SCREEN_FAX           =?
      ,SCREEN_PDF           =?
      ,AUTOEXP_EMAIL        =?
      ,AUTOEXP_FAX          =?
      ,AUTOEXP_PDF          =?
      ,PRICE_TYPE           =?
      ,PT_STATUS   =?
      ,dist_key             = ?
      ,PERM_PREIS_KZ        = ?
      ,ARTEXCHANGE_SEARCH  = ?
      ,MAND_CODE       =?
      ,AUTO_ARTEXCHANGE_SEARCH = ?
	  ,SPT_DIST_KZ         =?
      ,STORE_TOUR1          =?
      ,STORE_TOUR2          =?
      ,STORE_TOUR3          =?
      ,STORE_TOUR4          =?
      ,SQS_RELEASE          =?
      ,CFA_TO_SG          =?
      ,DSD_SUPP_WHITELIST =?
      ,UPD_PRICE          =?
      ,SQS_BOX_CAP        =?
      ,STOC_FULLTEXT      =?
      ,SHRINKAGE_STOC_CORR_TYP      =?
      ,SHRINKAGE_PRICE_CORR_TYP     =?
      ,MAND_TYPE          =?
   WHERE EKSG_XD_ID         = ? 
"""
  //--,HOLD_MDLS_EXP   	             = ?

  /* Query to add/insert the new PUAR */
  def getPUARInsertQuery(parent: PuarchaseAreaEntity): StringBuffer = {
    val KZ_BKZ = if (parent.excluDCStore) "1" else "0"
    val KZ_EK_PREIS_PFLEGE = if (parent.bubpToCB) "1" else "0"
    val KZ_VK_PREIS_MARKT_PFLEGE = if (parent.spToMD) "1" else "0"
    val KZ_MISCH_EK_PREIS_LAGER = if (parent.nfpValidForDC) 1 else 0
    val KZ_BEST_SCHEMA = if (parent.orderSchema) "1" else "0"
    val HOLD_MDLS_EXP = if (parent.holdMdlsExp) 1 else 0
    val CONSIDER_ONLYGRE = if (parent.considerOnlyGre) "1" else "0"
    val DISTRIBUTION_KEY = if (parent.getDistributionKey) "1" else "0"
    val MDLS_PRICE = if (parent.mdlsPrice) "1" else "0"
    val SCREEN_EMAIL = if (parent.EmailCheck) "1" else "0"
    val SCREEN_FAX = if (parent.FaxCheck) "1" else "0"
    val SCREEN_PDF = if (parent.PdfCheck) "1" else "0"
    val AUTOEXP_EMAIL = if (parent.emailDrop) "1" else "0"
    val AUTOEXP_FAX = if (parent.FaxDrop) "1" else "0"
    val AUTOEXP_PDF = if (parent.PdfDrop) "1" else "0"
    val ARTEXCHANGE_SEARCH = parent.articleExchangeSearchTyp
    val AUTO_ARTEXCHANGE_SEARCH = parent.autoArticleExchangeSearchTyp
    val PRICE_TYPE = parent.isSelect
    val PT_STATUS = if (parent.considerType4Display) "1" else "0"
    val SPT_DIST_KZ = if (parent.splitDist) 1 else 0
    val STORE_TOUR1 = if (parent.storeTour1) 1 else 0
    val STORE_TOUR2 = if (parent.storeTour2) 1 else 0
    val STORE_TOUR3 = if (parent.storeTour3) 1 else 0
    val STORE_TOUR4 = if (parent.storeTour4) 1 else 0
    val PERM_PREIS_KZ = if (parent.getbubpPerm) 1 else 0
    val SQS_RELEASE= if(parent.sqsReleaseMode) 1 else 0
    val CFA_TO_SG  = if(parent.cfaToSg) 1 else 0
    val DSD_SUPP_WHITELIST = if(parent.dsdSuppWhitelist) 1 else 0
    val UPD_PRICE= if(parent.updatePrice) 1 else 0
    val SQS_BOX_CAP=if(parent.sqsBoxCap) 1 else 0
    val STOC_FULLTEXT=if (parent.sortTextCheck != null && !parent.sortTextCheck.equals("")) parent.sortTextCheck.split("-").map { x => x.toUpperCase() }.mkString("-") else ""
     val SHRINKAGE_STOC_CORR_TYP=if (parent.shrinkageStockType != null && !parent.shrinkageStockType.equals("")) parent.shrinkageStockType else ""
    val SHRINKAGE_PRICE_CORR_TYP=if (parent.shrinkagePriceType != null && !parent.shrinkagePriceType.equals("")) parent.shrinkagePriceType else ""
    val MAND_TYPE = parent.mand4StoreType
    val MAND_CODE = if (parent.mandAsstCode4Store != null && !parent.mandAsstCode4Store.equals("")) parent.mandAsstCode4Store.split(",").map { x => x.toUpperCase() }.mkString(",") else ""
    /* Note: The puar number must be exists in RT_C_EKSG table */

    var sbInsertPUARQuery: StringBuffer = new StringBuffer("insert into ZB_EKSG_XD (EKSG_XD_ID, KZ_BKZ, KZ_EK_PREIS_PFLEGE, KZ_VK_PREIS_MARKT_PFLEGE, ")
      .append("KZ_MISCH_EK_PREIS_LAGER, KZ_BEST_SCHEMA, VORBEST_TAGE_VOR_PROJEKTSTART,")
      .append("ZEITRAUM_KOPIE_PROD_ZUORD, ERST_PERS_NR, EKSG, ")
      .append("ERST_DAT, AEND_PERS_NR, LETZ_AEND_DAT, KZ_AUTO_MENGEN_UEBERN, HOLD_MDLS_EXP,EMAIL_NAME, DIST_KEY, CONSIDER_ONLYGRE,PT_STATUS,MDLS_PRICE,SCREEN_EMAIL,SCREEN_FAX,SCREEN_PDF,AUTOEXP_EMAIL,AUTOEXP_FAX,AUTOEXP_PDF,ARTEXCHANGE_SEARCH,AUTO_ARTEXCHANGE_SEARCH,PRICE_TYPE,SPT_DIST_KZ,STORE_TOUR1,STORE_TOUR2,STORE_TOUR3,STORE_TOUR4,PERM_PREIS_KZ,SQS_RELEASE,CFA_TO_SG,DSD_SUPP_WHITELIST,UPD_PRICE,SQS_BOX_CAP,STOC_FULLTEXT,SHRINKAGE_STOC_CORR_TYP,SHRINKAGE_PRICE_CORR_TYP,MAND_TYPE,MAND_CODE) values ( ")

      .append("HAZ_SEQ01.nextval, ")
      .append("'").append(KZ_BKZ).append("' , ")
      .append("'").append(KZ_EK_PREIS_PFLEGE).append("' , ")
      .append("'").append(KZ_VK_PREIS_MARKT_PFLEGE).append("' , ")
      .append(KZ_MISCH_EK_PREIS_LAGER).append(", ")
      .append("'").append(KZ_BEST_SCHEMA).append("' , ")
      .append(parent.stockOrderPerlTime).append(", ")
      .append(parent.copyPeriodSupplier).append(", ")
      .append("'").append(userID).append("' , ")
      .append(parent.puar).append(", ")
      .append(" sysdate ").append(", ")
      .append("'").append(userID).append("' , ")
      .append(" sysdate ").append(", ")
      .append(parent.quantityValues).append(", ")
      .append(HOLD_MDLS_EXP).append(",")
      .append("'").append(parent.emailLOV).append("'  ,")
      .append("'").append(DISTRIBUTION_KEY).append("' ,")
      .append("'").append(CONSIDER_ONLYGRE).append("' ,")
      .append("'").append(PT_STATUS).append("' ,")
      .append("'").append(MDLS_PRICE).append("' ,")
      .append("'").append(SCREEN_EMAIL).append("' ,")
      .append("'").append(SCREEN_FAX).append("' ,")
      .append("'").append(SCREEN_PDF).append("' ,")
      .append("'").append(AUTOEXP_EMAIL).append("' ,")
      .append("'").append(AUTOEXP_FAX).append("' ,")
      .append("'").append(AUTOEXP_PDF).append("' ,")
      .append("'").append(ARTEXCHANGE_SEARCH).append("' ,")
      .append("'").append(AUTO_ARTEXCHANGE_SEARCH).append("' ,")
      .append("'").append(PRICE_TYPE).append("' ,")
      .append("'").append(SPT_DIST_KZ).append("' ,")
      .append("'").append(STORE_TOUR1).append("' ,")
      .append("'").append(STORE_TOUR2).append("' ,")
      .append("'").append(STORE_TOUR3).append("' ,")
      .append("'").append(STORE_TOUR4).append("' ,")
      .append(PERM_PREIS_KZ).append(",")
      .append("'").append(SQS_RELEASE).append("' ,")
      .append("'").append(CFA_TO_SG).append("' ,") 
      .append("'").append(DSD_SUPP_WHITELIST).append("' ,")
      .append("'").append(UPD_PRICE).append("' ,")
      .append("'").append(SQS_BOX_CAP).append("' ,")
      .append("'").append(STOC_FULLTEXT).append("' ,")
      .append("'").append(SHRINKAGE_STOC_CORR_TYP).append("' ,")
      .append("'").append(SHRINKAGE_PRICE_CORR_TYP).append("' ,")
      .append("'").append(MAND_TYPE).append("' ,")
      .append("'").append(MAND_CODE).append("'").append(")")

    sbInsertPUARQuery
  } //end of getPUARInsertQuery

  /* Query to get the PUAR initial values, to load it in the combo selection */
  var sbPuarIniValQuery = """
select EKSG from (
         SELECT EKSG, GUELTIG_AB, GUELTIG_BIS, ZEK_NAME, ZEK_RESRT, ZEK_LEITR, EKSG_BEZ, AUSSCHL_NEU_LIST, ERST_DAT, 
                  LETZ_AEND_DAT, ERST_PERS_NR, AEND_PERS_NR FROM RT_EKSG)  
	where trunc(sysdate) between gueltig_ab and gueltig_bis 
  order by EKSG 
"""

  /* Query to get the PUAR record, for a given PUAR */
  var sbGetPuarQuery = """
select eksg_xd_id as ID, eksg as PUAR,  
      kz_ek_preis_pflege as BUBPToCB,   
      kz_vk_preis_markt_pflege as SPToMD,   
      kz_misch_ek_preis_lager as NEFValidPerDC,   
      kz_bkz as ExclusiveDCOrStore,   
      kz_best_schema as OrderScheme,   
      vorbest_tage_vor_projektstart as StockOrderPerlTime,   
      zeitraum_kopie_prod_zuord as CopyPeriodSupplAss,   
      kz_auto_mengen_uebern as Quantity ,
      EMAIL_NAME  as emailLOV,
      DIST_KEY as dist_key,
      CONSIDER_ONLYGRE as considerOnlyGre,
      MDLS_PRICE as mdlsPrice ,
      SCREEN_EMAIL as screen_email,
      SCREEN_FAX as screen_fax,
      SCREEN_PDF as screen_pdf,
      AUTOEXP_EMAIL as autoExp_email,
      AUTOEXP_FAX  as autoExp_fax,
      AUTOEXP_PDF as autoExp_pdf,
      PERM_PREIS_KZ as BUBP_Permanent,
      MAND_CODE as MAND_ASS_CODE,
	  SPT_DIST_KZ as splitDistribution,
      STORE_TOUR1 as storeTour1,
      STORE_TOUR2 as storeTour2,
      STORE_TOUR3 as storeTour3,
      STORE_TOUR4 as storeTour4,
      SQS_RELEASE as sqsRelease,
      CFA_TO_SG   as cfa_to_sg,
      DSD_SUPP_WHITELIST as dsd_supp_whitelist,
      UPD_PRICE as updprice,
      SQS_BOX_CAP as sqsBoxCap,
      STOC_FULLTEXT as sortFullText,
      SHRINKAGE_STOC_CORR_TYP as shrinkageStockType,
      SHRINKAGE_PRICE_CORR_TYP as shrinkagePriceType
  from ZB_EKSG_XD 
  where eksg = ?  
"""

  /* Query to fetch cutoff time by giving puar, sl and store 
   * only form store exception related cutofftime */
  var sbGetCutofftime = """
select distinct SalesLine.vl as SL, Store.bkz as STORE,  PuarSLCutOffTimes.best_ende_zeit1 as CUT_OFF_TIME_1, 
		  PuarSLCutOffTimes.best_ende_zeit2 as CUT_OFF_TIME_2,  PuarSLCutOffTimes.VL_ID as SL_ID, PuarSLCutOffTimes.EKSG_BEST_ENDE_XD_ID as CFT_ID,
	  	  PuarSLCutOffTimes.SSS_START as self_service_start_time, PuarSLCutOffTimes.SSS_END as self_service_end_time,
        PuarSLCutOffTimes.SSS_ALLOWED as self_service_enabled,PuarSLCutOffTimes.STK_DEALLOW_START as stock_deallocation_start_time,PuarSLCutOffTimes.STK_DEALLOW_END as stock_deallocation_end_time,PuarSLCutOffTimes.PORT1 as port1,PuarSLCutOffTimes.PORT2 as port2
	from 
		  ZB_EKSG_BEST_ENDE_XD PuarSLCutOffTimes  
	 inner join 
		  ZB_EKSG_XD PurchaseArea on PuarSLCutOffTimes.EKSG_XD_ID=PurchaseArea.EKSG_XD_ID  
	 inner join 
		  ZB_VL DBSalesLine on PuarSLCutOffTimes.VL_ID = DBSalesLine.VL_ID, 
		  ( SELECT VL, VL as VL_PK, GUELTIG_AB, GUELTIG_AB as GUELTIG_AB_PK, GUELTIG_BIS, HIER_LFD, 
		  VL_BEZ, KZ_WWS, KZ_APPLIKATION, ERST_DAT, LETZ_AEND_DAT, ERST_PERS_NR, AEND_PERS_NR, LAND_SL, SPRACH_KZ    
		  FROM RT_VL2  WHERE  KZ_WWS != 899 ) SalesLine, 
		  ( SELECT  *  FROM  zb_rt_bkz2_view  WHERE 
		  trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis  
		  AND NVL(kz_schliessung,0) =  0  
		  AND NVL(kz_bkz_art,0) = 0  
		  AND bkz != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE',555 )  ) Store  
	where 
		  PurchaseArea.eksg = ?  
      and SalesLine.vl = ?
      and Store.bkz = ?
		  and DBSalesLine.hier_lfd=SalesLine.hier_lfd  
		  and (trunc(sysdate) between SalesLine.gueltig_ab and SalesLine.gueltig_bis)  
		  and Store.HIER_LFD=PuarSLCutOffTimes.hier_lfd_markt  
		  and (trunc(sysdate) between Store.gueltig_ab and Store.gueltig_bis)
"""

}//end of puartabglue

