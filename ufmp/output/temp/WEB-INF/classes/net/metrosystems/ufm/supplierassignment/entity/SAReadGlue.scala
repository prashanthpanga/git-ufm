package net.metrosystems.ufm.supplierassignment.entity

import java.sql.SQLException
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import java.util.Date
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootAppConstants
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.ufm.common.util.MRPUtils
import net.metrosystems.ufm.suppliercommunication.entity.SCBBXDRUSHGlue
import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
import net.metrosystems.ufm.suppliercommunication.email.Message
import java.sql.{ PreparedStatement, SQLException, Connection, CallableStatement, ResultSet, Types }
import net.metrosystems.ufm.palfactor.service.PalFactorService
import org.springframework.beans.factory.annotation.Autowired

import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.base.util.DateUtil._
import net.metrosystems.base.util.UFMLogger
import SAReadGlue.log

object SAReadGlue {
  val log = UFMLogger.namedLog(classOf[SAReadGlue].getCanonicalName()) 
}

@serializable
class SAReadGlue(filterEnty: SASelFilterEntity,palSAFactorService:PalFactorService) extends DBGlue[SAFlatEntity] {
  /*val promoQry ="""
             select   nw.werb_id as promoId
                    ,nwz.zeitr_von as validFrom
                    ,nwz.zeitr_bis as validTo 
                    ,nwa.vk_preis_eur as promoPrice,
                     nwa.art_nr  art_nr ,
                     nwa.var var ,
                     nwa.gebi_nr gebinr,
                    nw.werb_id  ,
                    nwz.hier_lfd hier_tfd 
            from  
            nb_werb_zeitraeume  nwz
            ,nb_werbungen nw
            ,nb_werb_artikel nwa
            where 1          =   1 
            and nwz.zeitr_id = nw.zeitr_id
            and nw.werb_id   = nwa.werb_id
            and  nw.werb_id=?
             AND nwa.art_nr       = ?
             AND nwa.var          = ?
             AND nwa.gebi_nr   = ?

                        
    """ 
  
      
 val qry4PromoYear  ="""
                      select werb_jahr  as promoYr
                                         FROM  nb_werb_ausgaben_view
                                        WHERE  werb_id = ? 
   
   """
 val qry4SaleInfo ="""
     select sumDe.menge_kolli as sales from nw_bewegung_art_werb sumDe
            where  sumDe.werb_jahr   = (select TO_NUMBER( TO_CHAR (SYSDATE, 'YYYY'))  from dual)
             AND sumDe.art_nr       = ?
             AND sumDe.var          = ?
             AND sumDe.vk_gebi_nr   = ?
             AND sumDe.werb_id      =  ?
             AND sumDe.hier_lfd     = ? 
  """
   val qry4DefaultPromoYear  =""" select TO_NUMBER( TO_CHAR (SYSDATE, 'YYYY')) as yr from dual """
   * 
   * 
   */


  def defaultMapping = (rs: ResultSet) => {
    new SAFlatEntity(rs.getString("ordType"), rs.getString("salesType"),
      rs.getInt("art"), rs.getInt("var"), rs.getInt("gebi"), rs.getInt("subSys"),
      rs.getFloat("dcMoq"), rs.getBoolean("dcOrderFactor"), rs.getInt("dcNo"), rs.getLong("ordNo"), rs.getString("expMdls"), rs.getString("expStore"), rs.getDate("ordDate"), rs.getDate("delDate"),rs.getInt("supplierNo"),
      rs.getFloat("soll_menge_1"), //rs.getFloat("soll_menge_2"), rs.getFloat("soll_menge_3"), rs.getFloat("soll_menge_4"),
      rs.getFloat("akt_menge_1"), //rs.getFloat("akt_menge_2"), rs.getFloat("akt_menge_3"), rs.getFloat("akt_menge_4"), 
      rs.getInt("projArtId"), rs.getLong("stOrdNr1"),rs.getLong("stOrdPosNr1"), rs.getInt("stHierLfd"), rs.getInt("sid"), rs.getString("stName"),
      rs.getLong("tid"), rs.getLong("tid_lief"), rs.getString("dsdRef"), rs.getString("status"), rs.getBoolean("fixed"), if(rs.getInt("IBC_KZ")==1)true else false)

  } // end of  defaultMapping() 
 var check: Boolean= true
 def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

  def save() = {}
  def save(entitiy: SAFlatEntity) = {}
  def update(entity: SAFlatEntity) = {}

  var utilGlue: Option[SAUtilGlue] = None
  lazy val lbStCatagory = getIslandStores
  /**Load the PAXD suppliers only once*/
  var paxdsupplierList =  ListBuffer[Long]()

  lazy val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filterEnty.orderDay)

  val filterCriteria = (ele: ArtDCStoreTreeEntity) => {
    (ele.projStatus.equalsIgnoreCase("IWO") && ele.projId == filterEnty.projektID && ele.bkCode <= 2 &&
      (filterEnty.orderDay.compareTo(ele.fromDt) >= 0 && filterEnty.orderDay.compareTo(ele.toDt) <= 0))
  }
  lazy val mdResult = artDcStInfoMap.filter(ele => filterCriteria(ele))


  /**get article list from In memory */
  def getMDArticleList() = {
    /** Get the In Memory Article Information */
    log.info(s"${RootAppConstants.TRANS_BEGIN} getMDArticleList SA process started."); val startTime1 = getLogTime
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    try {
      log.info(s"${RootAppConstants.TRANS_BEGIN} getMDArticleList SA Inmemory process started.");
      mdArtList = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(DateUtil.getDate(filterEnty.deliveryDaySID)).values.toList).filter(_.eksg == filterEnty.puar).filter(_.projId == filterEnty.projektID)
      log.info(s"${RootAppConstants.TRANS_END} getMDArticleList SA Inmemory Ended."+ getLogDuration(startTime1));
    } catch {
      case e: Exception => {
        log.debug("In Memory Article  Failed:", e)
        throw new Exception("In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArtList.size)
    log.info(s"${RootAppConstants.TRANS_END} getMDArticleList SA process ended.")
    mdArtList
  } //end of getMDArticleList
 /* def getPromotionForOneArticle( selectedArt:SAArticleEntity ) : PromotionEntity={
    var v=selectedArt
    var con: Connection = null
    var rs: java.sql.ResultSet = null
    var rsDetails: java.sql.ResultSet = null
    var pStmt: PreparedStatement = null
    var pStmtSaleInfo: PreparedStatement = null
    var pStmtPromoYr: PreparedStatement = null
    var  promoDetail:PromotionEntity=null
    promoDetail = PromotionEntity(selectedArt.promotion.toLong, 20, selectedArt.ordDay, selectedArt.delDay, 0L)

    try {
      con = RootApp.datasource.getConnection()
      pStmt = con.prepareStatement(promoQry.toString())
      pStmtPromoYr = con.prepareStatement(qry4PromoYear.toString())
      pStmtSaleInfo = con.prepareStatement(qry4SaleInfo.toString())
      log.debug(" promotionQry:" + promoQry.toString())
      log.debug(" qry4PromoYear:" + qry4PromoYear.toString())
      log.debug(" qry4SaleInfo:" + qry4SaleInfo.toString())
      pStmt.setLong(1, selectedArt.promotion.toLong)
      pStmt.setInt(2, selectedArt.artNr)
      pStmt.setInt(3, selectedArt.varNr)
      pStmt.setInt(4, selectedArt.gebiNr)
      rs = pStmt.executeQuery()

      if (rs.next()) {
        val promoId = rs.getLong("promoId")
        val promoPrice = rs.getFloat("promoPrice")
        val validFrom = DateUtil.toUtilDate(rs.getDate("validFrom"))
        val validTo = DateUtil.toUtilDate(rs.getDate("validTo"))

         promoDetail = PromotionEntity(promoId, promoPrice, validFrom, validTo, 0L)
        
      }
      get the sales(abgang) information  
      if(promoDetail!=null&&rs!=null&& false){
      var kk=rs.getLong("hier_tfd")
      pStmtSaleInfo.setInt(1, selectedArt.artNr)
      pStmtSaleInfo.setInt(2, selectedArt.varNr)
      pStmtSaleInfo.setInt(3, selectedArt.gebiNr)
      pStmtSaleInfo.setLong(4, selectedArt.promotion.toLong)
      pStmtSaleInfo.setLong(5,rs.getLong("hier_tfd"))
      rsDetails=pStmtSaleInfo.executeQuery();
      if(rsDetails.next()){
         promoDetail.abgang = rs.getFloat("sales")
      }
      }
      

    } catch {
      case e: Exception =>
        log.error(" getPromoEntities() falied " ,e)
        throw e
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if (pStmtPromoYr != null) pStmtPromoYr.close()
      if (pStmtSaleInfo != null) pStmtSaleInfo.close()
      if (con != null) con.close()
    }
    promoDetail
  }
   private def getPromoSalesInfo(promoId: Long, promoYr:Int, con: Connection, pStmt: PreparedStatement): Float = {
    var salesInfo = 0f
    var rs: java.sql.ResultSet = null
    var isExistPromoYr = false
    try {
      pStmt.setLong(1, promoYr)
//      pStmt.setInt(2, sqae.artNr)
//      pStmt.setInt(3, sqae.varNr)
//      pStmt.setInt(4, sqae.salesBdl)
//      pStmt.setLong(5, promoId)
//      pStmt.setInt(6, stHiefLfd)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        salesInfo = rs.getFloat("sales")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getPromoSalesInfo() falied " ,e)
        throw e
    } finally {
      if (rs != null) rs.close()
    }
    salesInfo
  } //end of getsalesInfo   
   def getPromoYear(promoId: Long, con: Connection, pStmt: PreparedStatement): Int = {
    var promoYr = 0
    var rs: java.sql.ResultSet = null
    var isExistPromoYr = false
    var pStmtDefPromoYr: PreparedStatement = null
    try {
      pStmtDefPromoYr = con.prepareStatement(qry4DefaultPromoYear.toString())
      pStmt.setLong(1, promoId)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        promoYr = rs.getInt("promoYr")
        isExistPromoYr = true
      } //end of while

      isExistPromoYr match {
        case false => promoYr = getDefPromoYear(con, pStmtDefPromoYr)
        case _ =>  
      }
    } catch {
      case e: Exception =>
        log.error(" getPromoYear() falied " ,e)
        throw e
    } finally {
      if (rs != null) rs.close()
      if (pStmtDefPromoYr != null) pStmtDefPromoYr.close()

    }
    promoYr
  } //end of getPromoYear     
     def getDefPromoYear(con: Connection, pStmt: PreparedStatement): Int = {
    var defPromoYr = 0
    var rs: java.sql.ResultSet = null
    try {
      rs = pStmt.executeQuery()
      while (rs.next()) defPromoYr = rs.getInt("yr")

    } catch {
      case e: Exception =>
        log.error(" getDefPromoYear() falied " ,e)
        throw e
    } finally {
      if (rs != null) rs.close()
    }
    defPromoYr
  }//end of getDefPromoYear   
*/ 
  /**get the article to display in UI */
  def getArticles(proArtId: Long = 0): ListBuffer[SAArticleEntity] = {
    val con = RootApp.datasource.getConnection()
    var saArtLb = ListBuffer[SAArticleEntity]()
    var totalStockOrdList = ListBuffer[SAAddStOrdRsltEntity]()
    var projMovedStockOrdList = ListBuffer[SAAddStOrdRsltEntity]()
    log.info(s"${RootAppConstants.TRANS_BEGIN} getArticles SA process started."); val startTime2 = getLogTime

    try {
      con.setAutoCommit(false)
      /**Initiate the additional glue information*/
      utilGlue = Some(new SAUtilGlue(con))

      /**Load PAXD suppliers information*/
      loadPAXDSuppliers()
      
      /**Get the required information*/
      saArtLb = getSAArtList(con, proArtId)
      con.commit()
       con.setAutoCommit(false)

      /**Article with Quantity condition*/
      if (filterEnty.artWithQuant) saArtLb = applyArtWithQtyFilter(saArtLb)

      /**Article with Quantity condition*/
      if (!filterEnty.quantityGap.equals("")) saArtLb = applyQtyGapFilter(saArtLb)

      /*if (filterEnty.supp != null && !filterEnty.supp.equals("") && saArtLb.size > 0) saArtLb = applySuppFilter(saArtLb)*/

      /**set the additional  article information */
      if (saArtLb.size > 0) setArticleInfo(saArtLb, con)

      /**Filtered article based on the  artDesc */
      if (filterEnty.artDesc != null && !filterEnty.artDesc.equals("") && saArtLb.size > 0) saArtLb = getArtBsdOnArtDescSearch(filterEnty.artDesc, saArtLb)

      
       /**Filtered article based on the  artDesc */
      if (filterEnty.merGroupId != null && !filterEnty.merGroupId.equals("") && saArtLb.size > 0) saArtLb = getMerchGrp(filterEnty.merGroupId, saArtLb)

      
      /**Filtered article based on the  Sg no */
      if (filterEnty.sgNo != null && !filterEnty.sgNo.equals("") && saArtLb.size > 0) saArtLb = getArtBsdOnSgNrSearch(filterEnty.sgNo, saArtLb)

      /**set Moq and BUBP price*/
      if (saArtLb.size > 0) setBUBPAndMoq(saArtLb, con)

      /**set online article description*/
      if (RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES) && saArtLb.size > 0) setArtOnlineAddlInfo(saArtLb, con)
      log.info("Start of Get Stock orders for selected project called..")
      if (saArtLb.size > 0) totalStockOrdList = getStkOrdsForSelProj(con)
      
      if (saArtLb.size > 0) projMovedStockOrdList = getProjMoveOrdForSelProj(con)
       log.info("End of Get Stock orders for selected project ..")
      /**set Stock order details*/
      if (saArtLb.size > 0) setStockOrdDetails(saArtLb, totalStockOrdList, projMovedStockOrdList)
     
     /** The below method is  commented as result of the discussion made with customer on 09.04.2014 on Stock order locking */
      /** To Unlock stock order for selected user  */
     // if (filterEnty.userID != null)  unlockStockOrdersForUser(con)
if (saArtLb.size > 0) {
        val isExpStaus = checkExportControl()
        if (isExpStaus._1 && isExpStaus._2) filterEnty.saAssortExpStatus = 1
        else if (isExpStaus._1) filterEnty.saAssortExpStatus = 2
      }
      //log.info("Supplierassignment Art List getArticles:" + saArtLb)
      /* Commit the total transaction */
      if (saArtLb.size > 0) setPalatFactor(saArtLb)
      con.commit()
      log.info("End getArticles")
    } catch {
      case e: Exception => {
        log.error(" SAReadGlue() => getArticles() operation is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /** do finally operations */
      log.info(s"${RootAppConstants.TRANS_END} getArticles SA process ended."+ getLogDuration(startTime2)); 
      if (utilGlue != None) utilGlue.get.closeStatements; utilGlue = None
      if (con != null) con.close()
    } //end of try	  
    saArtLb
  } // end of getArticles

/** Operation to Export Control for MDLS/STORE */
  def checkExportControl(): (Boolean, Boolean) = {
    var pStmt: PreparedStatement = null
    var pStmt1: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val msgs = ListBuffer[Message]()
    var mdlsExpDone = false
    var storeExpDone = false
    var isExported = false
    var isZeroStatusExist = false
    val exportControlQuery = getExpControlId 
    val ordTypList = if(filterEnty.assortType==3) List(RootAppConstants.IF_153_STOREORDER_BBXD_DSD) 
    else List(RootAppConstants.IF_153_STOREORDER_BBXD,RootAppConstants.IF_105_MDLSORDER_BBXD)
    val con = RootApp.datasource.getConnection
    try {
      ordTypList.foreach{exportType => {
      log.debug("ExportControl" + exportControlQuery)
      pStmt = con.prepareStatement(exportControlQuery)
      pStmt.setDate(1, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
      pStmt.setDate(2, DateUtil.toSqlDate(filterEnty.orderDay))
      pStmt.setInt(3, exportType)
      if(filterEnty.cutOffTime=="1+2") 
        pStmt.setInt(4, 1) 
      else
        pStmt.setInt(4, filterEnty.cutOffTime.toInt)
      pStmt.setInt(5, RootApp.vl_HierLfd)
      pStmt.setLong(6, filterEnty.projektID)

     

      rs = pStmt.executeQuery()

      while (rs.next()) {
        if (rs.getInt("ecId") != 0 && !isExported) {
          isExported = true
          if(rs.getInt("status") ==0) isZeroStatusExist = true
          if(exportType == RootAppConstants.IF_105_MDLSORDER_BBXD.intValue()) mdlsExpDone = true
          else if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue()|| exportType == RootAppConstants.IF_153_STOREORDER_BBXD_DSD) storeExpDone = true
        }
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
  private def getSAArtList(con: Connection, proArtId: Long = 0): ListBuffer[SAArticleEntity] = {
   // var isInsertQry=true
    log.info(s"${RootAppConstants.TRANS_BEGIN} getSAArtList SA process started."); val startTime3 = getLogTime
    if(filterEnty.supp != null && !filterEnty.supp.equals(""))
        {
          val query4ArtInfoSup = qry4ArtInfoSuppQuery(proArtId,true)
          log.debug("insert query"+query4ArtInfoSup)
          _saveAndStayOpen(query4ArtInfoSup, setSAFilterParams(proArtId,true),con)
   
        }
    val query4ArtInfo = qry4ArtInfo(proArtId,false)
    log.debug("Executing query in SA Read Glue" + query4ArtInfo)

    log.info(s"${RootAppConstants.TRANS_END} getSAArtList SA process ended."+ getLogDuration(startTime3));
    val flatLb = _loadAndStayOpen(query4ArtInfo, setSAFilterParams(proArtId,false),con)
    ListBuffer().++=:(saArtFunc(flatLb).map(ele => saArtDcFunc(ele._1, ele._2)))
  }
  
  def setSAFilterParams(proArtId: Long = 0,isInsertQry:Boolean=false)={
     val params = ListBuffer[Any]()
    params.+=(filterEnty.projektID)
    params.+=(DateUtil.toSqlDate(filterEnty.orderDay))
    params.+=(DateUtil.toSqlDate(filterEnty.deliveryDaySID))
    if (filterEnty.cutOffTime.equals("1+2")) { params.+=(1); params.+=(2) } else params.+=(filterEnty.cutOffTime)
    //Additional filters
    fillAdditionalParams(params, proArtId,isInsertQry)
    params.+=(DateUtil.toSqlDate(filterEnty.orderDay))
    params.+=(DateUtil.toSqlDate(filterEnty.deliveryDaySID))
    params.+=(filterEnty.projektID)
    //Additional filters
    fillAdditionalParams(params, proArtId,isInsertQry)
    params.toList
   
  }
    
    
    val saArtFunc = (liFlatEnty: List[SAFlatEntity]) => liFlatEnty.groupBy(saArtKey(_)).toSeq.filter(mapEle => mapEle._2.filter(_.ordType != "DSD").size > 0)

  val saArtDcFunc = (saArtEnty: SAArticleEntity, liFlatEnty: List[SAFlatEntity]) => {
    liFlatEnty.groupBy(saDCKey(_)).map(ele => saArtEnty.dcList.+=(saArtDcStFunc(ele._1, ele._2,saArtEnty)))

    val allSuppliers = saArtEnty.dcList.flatMap(_.supplierList)
    saArtEnty.supplierList_=(getSuppliers(allSuppliers, RootAppConstants.ARTICLE,saArtEnty.avg))
    saArtEnty.sperrStatus_=(saArtEnty._sperrStatus)
    saArtEnty.evaluateCalcFields()
    saArtEnty
  }

  val saArtDcStFunc = (saDcEnty: SADCEntity, liFlatEnty: List[SAFlatEntity],saArtEnty: SAArticleEntity) => {
    saDcEnty.clearLbs()

    val mdr = mdResult.filter(_.dcId == saDcEnty.dcNo)

    liFlatEnty.groupBy(saStKey(_)).map(ele => {
      ele._1.dcNo_=(saDcEnty.dcNo)
      /**Prepare different list's for store level*/
      prepareStoreSubLists(ele._1, ele._2, mdr)
      saDcEnty.addStore(ele._1)
    })
   
    val allSupp = saDcEnty.stores.flatMap(_.supplierList)
    val allStock = saDcEnty.stores.flatMap(_.stockList)
    /**Maintain the bbxd/paxd order map information*/
    saDcEnty.xdOrdMap_=(HashMap(allSupp.groupBy(_.orderNo).toSeq: _*))
    /**Maintain the stock order map information*/
    saDcEnty.stkOrdMap_=(HashMap(allStock.groupBy(_.orderNo).toSeq: _*))
    /**Maintain supplier information at dc level*/
    saDcEnty.supplierList_=(getSuppliers(allSupp, RootAppConstants.DC,saArtEnty.avg))
    /**Maintain stock order information at dc level*/
    saDcEnty.stockList_=(getStockOrds(allStock, RootAppConstants.DC))
    saDcEnty.evaluateCalcFields()
    
     /*setting store category i.e where ISLAND/ MAIN Land store  */
          saDcEnty.stores.foreach(stEle => {
            val tplOpt = lbStCatagory.filter(_._2 ==  stEle.storeHierLfd).headOption
            tplOpt.isDefined match {
              case true => {  stEle.isIslandStore_=(true) ; stEle.storeGroupId_=(tplOpt.get._1) }
              case false => /*it is main land store */
            } // end of match 
          })

    /**Apply the filter condition store with quantity*/
    filterEnty.storesWithQuant.booleanValue match {
      case true => { val wishSts = saDcEnty.stores.filter(_.wishQuantity > 0);saDcEnty.dbStores_=( saDcEnty.stores.filter(_.wishQuantity == 0)); saDcEnty.stores.clear; saDcEnty.stores_=(wishSts) }
      case _ =>
      /**Nothing Done*/
    }
    saDcEnty.sperrStatus_=(saDcEnty._sperrStatus)
    saDcEnty.dcDelDate=DateUtil.today
    saDcEnty
  }

  val saArtKey = (safEnty: SAFlatEntity) => { val saEnty=SAArticleEntity(safEnty.art, safEnty.variant, safEnty.gebi, safEnty.subSys, safEnty.projArtId, safEnty.salesOrdDay, safEnty.salesDelDay,"")
     saEnty.setIBCheck_=(safEnty.IBCheck)
      saEnty}

  val saDCKey = (safEnty: SAFlatEntity) => SADCEntity(safEnty.dcNo)

  val saStKey = (safEnty: SAFlatEntity) => SAStoreEntity(safEnty.sid, safEnty.stName, safEnty.stHierLfd)

  def prepareStoreSubLists(saStEnty: SAStoreEntity, liFlatEnty: List[SAFlatEntity], mdr: List[ArtDCStoreTreeEntity]) = {
    saStEnty.clearLbs()
    saStEnty.soll_menge_1 = liFlatEnty.maxBy(_.soll_menge_1).soll_menge_1

    /*saStEnty.soll_menge_2 = liFlatEnty.maxBy(_.soll_menge_2).soll_menge_2
    saStEnty.soll_menge_3 = liFlatEnty.maxBy(_.soll_menge_3).soll_menge_3
    saStEnty.soll_menge_4 = liFlatEnty.maxBy(_.soll_menge_4).soll_menge_4*/

    val filteredLiFlatEnty = liFlatEnty.filter(_.ordType != "DSD")
    if(!filteredLiFlatEnty.isEmpty) {
       saStEnty.tid_=(filteredLiFlatEnty.head.tid) //filling the store tids except the DSD Order Type
	   saStEnty._fixed_=(filteredLiFlatEnty.head.fixed)
    }
    saStEnty.fixedDBValue_=(saStEnty.fixed)
    saStEnty.stOrdNr1_=(liFlatEnty.maxBy(_.stOrdNr1).stOrdNr1)
    saStEnty.stOrdPos1_=(liFlatEnty.maxBy(_.stOrdPos1).stOrdPos1)
    
    /**filling order information*/
    liFlatEnty.groupBy(_.ordType).map(ele => {
      ele._1 match {
        case "BBSU" => saStEnty.supplierList_=(fillOrderEntity(ele._2).toList)
        case "STOC" => saStEnty.stockList_=(fillOrderEntity(ele._2).toList)
        case "DSD" => saStEnty.dsdOrdList_=(fillOrderEntity(ele._2).toList)
        case _ =>
        /**Nothing done*/
      }
    })
    
    val sprrStatusOption = mdr.filter(ele => (ele.avg ==  liFlatEnty.head.avg & ele.hierLfd == saStEnty.storeHierLfd)).headOption
    (sprrStatusOption != None) match {case true => saStEnty.sperrStatus= sprrStatusOption.get.bkCode; case false => }
    
    saStEnty.evaluateCalcFields()
  }

  def fillOrderEntity(liFlatEnty: List[SAFlatEntity]): ListBuffer[SAOrderEntity] = {
    val lb = ListBuffer[SAOrderEntity]()
    liFlatEnty.foreach(fb => {
      val ele = SAOrderEntity()
      ele.orderType_=(fb.ordType)
      ele._orderNo_=(fb.ordNo.toString)
      ele._supplierNo_=(fb.suppNo)
      ele._orderQuantity_=(fb.akt_menge_1)
      //ele._akt_menge2_=(fb.akt_menge_2)
      //ele._akt_menge3_=(fb.akt_menge_3)
      //ele._akt_menge4_=(fb.akt_menge_4)
      ele.tid_=(fb.tid)
      ele.tid_lief_=(fb.tid_lief)
      ele.sid_=(fb.sid)
      ele.storeHlfd_=(fb.stHierLfd)
      ele.storeStatus_=(fb.expStore) //In DSD case, it represent DSD order status
      ele.mdlsStatus_=(fb.expMdls)
      ele.ordStatus_=(fb.ordStatus)
      ele.levelMode_=(RootAppConstants.STORE)
      //ele.evaluateCalcFields()
      lb.+=(ele)
    })
    lb
  }

  def getSuppliers(lb: ListBuffer[SAOrderEntity], levelMode: String,avg:ArtVarGeb=null): List[SAOrderEntity] = {
    val ordEntyLb = ListBuffer[SAOrderEntity]()
   // /**Get the PAXD supplier's List*/
    //val paxdsupplierList = utilGlue.get.getPaxdSupplierList()
val lst=lb.groupBy(_.supplierNo).keySet

    lb.groupBy(_.supplierNo).foreach(ele => {
      val supp = SAOrderEntity()
      supp._supplierNo_=(ele._1)
      supp._orderQuantity_=(ele._2.foldLeft(0f)(_ + _.orderQuantity))
      supp.levelMode_=(levelMode)
      supp._orderNo_=(ele._2.head.orderNo)
      supp.ordStatus_=(ele._2.head.ordStatus)
      supp.orderType_=(ele._2.head.orderType)
      supp.tid_lief_=(ele._2.head.tid_lief)
      /**Check the supplier's is a PAXD or not*/
      supp._orderNo_=(ele._2.head.orderNo)
      if (paxdsupplierList.contains(ele._1)) supp.isPAxdSupp_=(true)
      ordEntyLb.+=(supp)
    })
    ordEntyLb.toList
  }

  /**Prepare stock order list*/
  def getStockOrds(lb: ListBuffer[SAOrderEntity], levelMode: String): List[SAOrderEntity] = {
    val stockEntyLb = ListBuffer[SAOrderEntity]()
    lb.groupBy(_.orderNo).foreach(ele => {
      val stock = SAOrderEntity()
      stock._orderNo_=(ele._1)
      stock._orderQuantity_=(ele._2.foldLeft(0f)(_ + _.orderQuantity))
      stock.tid_=(ele._2.head.tid)
      stock.tid_lief_=(ele._2.head.tid_lief)
      stock.orderType_=(ele._2.head.orderType)
      stock.levelMode_=(levelMode)
      stock.dbStockQuantity_=(stock.orderQuantity)
      stockEntyLb.+=(stock)
    })
    stockEntyLb.toList
  }

  def fillAdditionalParams(params: ListBuffer[Any], proArtId: Long = 0,isInsertQry:Boolean=false) = {
    if (filterEnty.artNo != null && !filterEnty.artNo.equals("")) setInputParam(filterEnty.artNo).foreach(ele => params.+=(ele.toInt)) else params.+=(1)
    
       if (isInsertQry && filterEnty.supp != null && !filterEnty.supp.equals("")) setInputParam(filterEnty.supp).foreach(ele => params.+=(ele.toInt)) else params.+=(1)
   
    if (filterEnty.subSysNo != null && !filterEnty.subSysNo.equals("")) setInputParam(filterEnty.subSysNo).foreach(ele => params.+=(ele.toInt)) else params.+=(1)
    
    if (proArtId != 0) params.+=(proArtId) else params.+=(1)
  }

  def setInputParam(strParam: String) = {
    val wordsArray = strParam.trim().split("[ ,;]+")
    wordsArray.toList
  }

  /**Get the PAXD supplier's List*/
  private def loadPAXDSuppliers(): Unit = {
    paxdsupplierList.clear
    paxdsupplierList = utilGlue.get.getPaxdSupplierList()
  }

  /**Apply article with qty condition */
  def applyArtWithQtyFilter(artLi: ListBuffer[SAArticleEntity]): ListBuffer[SAArticleEntity] = {
    val saArtEntites = ListBuffer[SAArticleEntity]()
    artLi.foreach(ele => {
      /**check the filter condition art with quantity */
      ele.wishQuantity > 0 match {
        case true => saArtEntites.+=(ele)
        case _ => /*Nothing done*/
      }
    })
    saArtEntites
  }

  /**Apply article with QuantityGap condition */
  def applyQtyGapFilter(artLi: ListBuffer[SAArticleEntity]): ListBuffer[SAArticleEntity] = {
    val saArtEntites = filterEnty.quantityGap match {
      case "<0" => artLi.filter(_._quantityGap < 0)
      case ">0" => artLi.filter(_._quantityGap > 0)
      case "=0" => artLi.filter(_._quantityGap == 0)
      case _ => artLi
    }
    saArtEntites
  }

  /**Apply filter on articles based on supplier numbers */
  def applySuppFilter(artLi: ListBuffer[SAArticleEntity]): ListBuffer[SAArticleEntity] = {
    val saArtEntites = ListBuffer[SAArticleEntity]()
    val suppList = setInputParam(filterEnty.supp)
    artLi.foreach(ele => {
      var isArtCanAdd = false
      suppList.foreach(supNo => if (!isArtCanAdd && ele.supplierList.groupBy(_.supplierNo).keySet.contains(supNo.toInt)) isArtCanAdd = true)
      if (isArtCanAdd) saArtEntites.+=(ele)
    })
    saArtEntites
  }

  /**
   * set the article information like article desc , sg nr, cbbnr etc..from "In Memory Data"
   */
  def setArticleInfo(artLi: ListBuffer[SAArticleEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    var artMD = ListBuffer[ArticleInfoEntity]()
    /* Get the In Memory Article Information */
    try {
      artMD = getMDArticleList()
    } catch {
      case e: Exception => {
        log.error("In memory data problem when seting the article information")
        throw e
      }
    }
    try {
      val artPromoList = new PromotionInfoGlue().getArtListPromoInfo(DateUtil.toSqlDate(filterEnty.deliveryDaySID), null, false, con)
      artLi.foreach(artEle => {
        val ele = artMD.filter(_.avg == artEle.avg)
        if (!ele.isEmpty) {
          artEle.sgNr_=(if (ele.head.sgNr != 0) ele.head.sgNr.toString() else null)
          artEle.cbb_=(ele.head.cntBundle)
          artEle.varDesc_=(ele.head.varDescription)
          artEle.desc_=(ele.head.articleDescription)
          artEle.sortText_=(ele.head.sortText)
          artEle.sizeText_=(ele.head.sizeText)
          artEle.merchGrp_=(ele.head.merchandiseGroup)
        } else {
          prst = con.prepareStatement(artInfoQry.toString())
          //prst.setDate(1, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
          prst.setInt(1, artEle.artNr)
          prst.setInt(2, artEle.varNr)
          prst.setInt(3, artEle.gebiNr)
          prst.setDate(4, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
          prst.setDate(5, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
          prst.setDate(6, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
          val rs = prst.executeQuery()
          while (rs.next()) {
            val sgNr = rs.getString("sgNr")
            artEle.sgNr_=(if (sgNr != null) sgNr else null)
            artEle.cbb_=(rs.getInt("content_bundle"))
            artEle.varDesc_=(rs.getString("varDesc"))
            artEle.desc_=(rs.getString("artDesc"))
            val sorttext = rs.getString("sorttext")
            val sizetext = rs.getString("sizetext")
            artEle.sortText_=(sorttext)
            artEle.sizeText_=(sizetext)
          } // end of while loop
          if (rs != null) rs.close()
        }

        val PromoArtEntity = artPromoList.filter(_.avg == artEle.avg)
        artEle.promotion = (if (!PromoArtEntity.isEmpty) PromoArtEntity.head.promotionId.toString() else "")

      })
    } catch {
      case sqlE: SQLException => {
        log.error("setArticleInfo  failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("setArticleInfo  failed:", e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
    } //end of try

  } // end  setArticleInfo

  /** Get the valid articles based on article description, search from SA article */
  def getArtBsdOnArtDescSearch(artDesc: String, artMD: ListBuffer[SAArticleEntity]): ListBuffer[SAArticleEntity] = {
    val artResult = ListBuffer[SAArticleEntity]()

    /** Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /** Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        val resDescCriteria = artDesc.replaceAll("%", "")
        artMD.foreach(ele => {
          if (ele.desc.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
            artResult.append(ele) // add to the list
          }
        })
      } else if (artDesc.trim().startsWith("%")) {
        val resDescCriteria = artDesc.replaceAll("%", "")
        artMD.foreach(ele => if (ele.desc.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } else if (artDesc.trim().endsWith("%")) {
        val resDescCriteria = artDesc.replaceAll("%", "")
        artMD.foreach(ele => if (ele.desc.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } else {
        artMD.foreach(ele => if (ele.desc.trim.equalsIgnoreCase(artDesc.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } // end of else 
    } // end of "artDesc" null check
    artResult
  } //end of getArtBsdOnArtDescSearch

  
   /** Get the valid articles based on article description, search from SA article */
  def getMerchGrp(merchGrp: String, artMD: ListBuffer[SAArticleEntity]): ListBuffer[SAArticleEntity] = {
    val artResult = ListBuffer[SAArticleEntity]()

    /** Apply article description filter, on master list */
    if (merchGrp != null && merchGrp.trim() != "") {
      /** Wild card search */
    if (merchGrp.trim().endsWith("/")) {
     
        artMD.foreach(ele => if (ele.merchGrp.trim().toLowerCase.startsWith(merchGrp.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } else {
        artMD.foreach(ele => if (ele.merchGrp.trim.equalsIgnoreCase(merchGrp.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } // end of else 
    } // end of "artDesc" null check
    artResult
  } //end of getArtBsdOnArtDescSearch

  
  
  /** Get the valid articles based on sg nr*/
  def getArtBsdOnSgNrSearch(sgNr: String, artMD: ListBuffer[SAArticleEntity]): ListBuffer[SAArticleEntity] = {
    val artResult = ListBuffer[SAArticleEntity]()
    if (sgNr != null && sgNr.trim() != "") {
      sgNr.split("[ ,;]+").distinct.foreach(sgNumb => {
        if (UFMUtils.checkIfNumber(sgNumb)) {
          artMD.foreach(ele => if (ele.sgNr == sgNumb) {
            artResult += (ele) // add to the List
          })
        }
      })
    }
    artResult
  } //end of getArtBsdOnSgNrSearch

  /**
   * To set the article additional info like art desc, sort text and size text
   */
  def setArtOnlineAddlInfo(saArtLi: ListBuffer[SAArticleEntity], con: Connection) = {
    saArtLi.foreach(ele => {
      val mdArts = RootApp.proxyMD.getArticleInfoMap(ele.ordDay, ele.avg, con).values
      mdArts.nonEmpty match {
        case true => {
          val mdArt = mdArts.head
          ele.desc_=(mdArt.articleDescription)
          ele.varDesc_=(mdArt.sortText)
          //ele.sizeText_=(mdArt.sizeText)
        }
        case false => /* Do nothing */
      }
    })
  } //end of setArtAdditonalInfo 

  /* To set MMS BUBP price  and Moq  */
  def setBUBPAndMoq(artLi: ListBuffer[SAArticleEntity], con: Connection): Unit = {
    /**Maintain the supplier Moq and Bubp information*/
    val supNameMap = HashMap[Int, String]()
    val dcNameMap = HashMap[Int, String]()

    var prstZTAIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    val prstBUBPIns = con.prepareStatement(tempCalcBUBPQuery.toString())
    log.debug(" prstBUBPIns:" + tempCalcBUBPQuery.toString())

    val defBUBPParamStmt = con.prepareStatement(defBUBPParamQuery.toString())
    log.debug(" defBUBPParamStmt:" + defBUBPParamQuery.toString())

    var defBUBParam = 0
    try {
      artLi.foreach(liEle => {
        prstZTAIns.setInt(1, liEle.artNr)
        prstZTAIns.setInt(2, liEle.varNr)
        prstZTAIns.setInt(3, liEle.gebiNr)
        prstZTAIns.addBatch()
      })
      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstZTAIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /** inserting 	data from ma_var_lief_dat to GTT table  "zb_t_temp_common" */
      prstBUBPIns.execute()

      /** Getting the default BUBP parameter */
      val defRs = defBUBPParamStmt.executeQuery()

      while (defRs.next()) {
        defBUBParam = defRs.getInt("bubpDefParam")
      } //end of while

      log.debug("defBUBParam:" + defBUBParam)
      /**Get all  changed price information*/
      val hmPrices = getProjectPriceInfo(con)

      artLi.foreach(eleArt => {
        /**Maintain the supplier Moq and Bubp information*/
        val supMoqMap = HashMap[Int, SAOrderEntity]()
        val dcMoqMap = HashMap[Int, SADCEntity]()
        val defBUBPDate = if (defBUBParam == 1) eleArt.delDay else eleArt.ordDay

        eleArt.supplierList.foreach(artSup => {
          val priceKey = hmPrices.get(SATempEntity(eleArt.avg, artSup.supplierNo))
          if (RootApp.considerMRP) {
            /** set VK gebi nr for the article to fetch store specific  BUBP, MRP & VAT values*/
            val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(defBUBPDate)
            val artDcStResultMap = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2
              && (defBUBPDate.compareTo(ele.fromDt) >= 0 && defBUBPDate.compareTo(ele.toDt) <= 0))).groupBy(_.avg)
            log.info("In-memory article dc store relation artDcStResultMap size :" + artDcStResultMap.size)
            artLi.foreach(ele => {
              artDcStResultMap.contains(ele.avg) match {
                case true => ele.vkGebiNr = artDcStResultMap(ele.avg).head.vkBdlNr
                case false =>
                  val vkGebiNr = new MRPUtils().getVkGebiNr(ele.artNr, ele.varNr, ele.gebiNr, defBUBPDate, con)
                  ele.vkGebiNr = if (vkGebiNr != 0) vkGebiNr else ele.gebiNr
              }
            })
            val dcHierlfd = getDcHierlfd(eleArt.dcList.head.dcNo, con)
            val bubp = new MRPUtils().getSABUBP(eleArt, artSup.supplierNo, dcHierlfd, defBUBPDate, con)
            artSup._bubp_=(bubp.toFloat);artSup.mmsBubp_=(bubp.toFloat)
            setBUBPPermValue(filterEnty.puar, artSup, con) //ufm-457
          } else {
          val bubpTuple = utilGlue.get.getBUBPPrice(eleArt.avg, artSup.supplierNo, eleArt.ordDay, eleArt.delDay, defBUBPDate)
          priceKey match {
            case Some(x) => {artSup._bubp_=(priceKey.get);artSup.mmsBubp_=(bubpTuple._1)}
            /**Get the bubp price for the given article ,var,suppNr and date */
            case _ => {artSup._bubp_=(bubpTuple._1);artSup.mmsBubp_=(bubpTuple._1)}
          }
           setBUBPPermValue(filterEnty.puar, artSup, con) //ufm-457
          /**Get the bubpUkz for the given article ,var,suppNr and date */
          artSup._bubp_ukz_=(bubpTuple._2)
          }
          /**Getting  moq and factor for  the DC and article*/
          val moqOrdFact = utilGlue.get.getSuppMOQAndFactor(eleArt.avg, artSup.supplierNo)
          val supNameKey = supNameMap.get(artSup.supplierNo)
          supNameKey match {
            case Some(x) => artSup.supplierName_=(supNameKey.get)
            case _ => artSup.supplierName_=(utilGlue.get.getSuppName(artSup.supplierNo))
          }
          artSup.supplierMoq_=(moqOrdFact._1)
          artSup.supplierOrderFactor_=(moqOrdFact._2)

          supMoqMap.+=(artSup.supplierNo -> artSup)
          supNameMap.+=(artSup.supplierNo -> artSup.supplierName)
        })
        /**set the moq in dc level*/
        eleArt.dcList.foreach(dc => {
          /** setting DC name,dcmoq, order factor if exist in Map then it will get from Map */
          val dcKey = dcMoqMap.get(dc.dcNo)
          dcKey match {
            case Some(x) => {
              val dcEnty = dcKey.get
              dc.dcMoq_=(dcEnty.dcMoq)
              dc.dcOrderFactor_=(dcEnty.dcOrderFactor)
            }
            case _ => {
              val liMoqOrdFact = utilGlue.get.getSuppMOQAndFactor(eleArt.avg, dc.dcNo)
              dc.dcName_=(utilGlue.get.getSuppName(dc.dcNo))
              dc.dcMoq_=(liMoqOrdFact._1)
              dc.dcOrderFactor_=(liMoqOrdFact._2)
              dcMoqMap.+=(dc.dcNo -> dc)
            }
          }
          val dcNameKey = dcNameMap.get(dc.dcNo)
          dcNameKey match {
            case Some(x) => {
              dc.dcName_=(dcNameKey.get)
            }
            case _ => {
              dc.dcName_=(utilGlue.get.getSuppName(dc.dcNo))
              dcNameMap.+=(dc.dcNo -> dc.dcName)
            }
          }

          /**set the supplier moq in dc level*/
          dc.supplierList.foreach(dcSup => {
            val key = supMoqMap.get(dcSup.supplierNo)
            key match {
              case Some(x) => fillBUBPAndMOQ(dcSup, key.get)
              case _ => /*nothing*/
            }
            val supNamekey = supNameMap.get(dcSup.supplierNo)
            supNamekey match {
              case Some(x) => dcSup.supplierName_=(supNamekey.get)
              case _ => /*nothing*/
            }
          })
          /**set the supplier moq in store level*/
          dc.stores.foreach(st => {
            st.supplierList.foreach(stSup => {
              val key = supMoqMap.get(stSup.supplierNo)
              key match {
                case Some(x) => fillBUBPAndMOQ(stSup, key.get)
                case _ => /*nothing*/
              }
              val supNamekey = supNameMap.get(stSup.supplierNo)
              supNamekey match {
                case Some(x) => stSup.supplierName_=(supNamekey.get)
                case _ => /*nothing*/
              }
            })
          })
        })
      }) // end of article    	  
      if (defRs != null) defRs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("setBUBP failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setBUBP  failed:" ,e)
        throw e
      }
    } finally {
      if (prstBUBPIns != null) prstBUBPIns.close()
      if (defBUBPParamStmt != null) defBUBPParamStmt.close()
    } //end of try

  } //end of setBUBP 

  def fillBUBPAndMOQ(eleSup: SAOrderEntity, mapEle: SAOrderEntity) = {
    eleSup._bubp_=(mapEle.bubp)
    eleSup.supplierMoq_=(mapEle.supplierMoq)
    eleSup.supplierOrderFactor_=(mapEle.supplierOrderFactor)
  }

  /**Find any stock order existing in particular article*/
  def stkOrdsForSelProjArtExists(selArt: SAArticleEntity, dcNo: Int): Boolean = {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
       val finalstkOrdsForSelProjArtExistsQry = stkOrdsForSelProjArtExistsQry + stkOrdsForSelProjArtExistsQryWhereClause
      pStmt = con.prepareStatement(finalstkOrdsForSelProjArtExistsQry)
      log.debug("Existing stock orders for selected article query:" + finalstkOrdsForSelProjArtExistsQry)
      pStmt.setDate(1, DateUtil.toSqlDate(selArt.delDay))
      pStmt.setInt(2, selArt.proArtId)
      pStmt.setInt(3, dcNo)
      rs = pStmt.executeQuery()
      if (rs.next() && rs.getInt(1) > 0) true else false
    } catch {
      case sqlE: SQLException => {
        log.error("stkOrdsForSelProjArtExists() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("stkOrdsForSelProjArtExists() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
  }

  /**Get all stock orders of a selected article*/
  def getStkOrdsForSelProjArt(projecktSLId: Int, delDate: Date, selArtProjId: Int, dcNo: Int) = {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    val rsltStkOrds = ListBuffer[SAAddStOrdRsltEntity]()
    var rs: ResultSet = null
    try {
       val finalStkOrdsForSelProjArtQry = getStkOrdsForSelProjArtQry + getClause
      pStmt = con.prepareStatement(finalStkOrdsForSelProjArtQry)
      log.debug("Existing stock orders for selected article query:" + finalStkOrdsForSelProjArtQry)
      pStmt.setDate(1, DateUtil.toSqlDate(delDate))
      pStmt.setInt(2, selArtProjId)
      pStmt.setInt(3, dcNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val ordQty = rs.getFloat(9)
        var grQty = rs.getFloat(10)
        if(rs.wasNull) grQty = Float.NaN
        val distQty = rs.getFloat(11)
        val remQty = (grQty.equals(Float.NaN)) match {
          case true => ordQty - distQty
          case false => grQty - distQty
        }
        val lockBy = rs.getString(12)
        val stOrdEnty = SAAddStOrdRsltEntity(rs.getLong(2), rs.getDate(3), rs.getString(13), ordQty, grQty, distQty, remQty)
        stOrdEnty.projecktArtId_=(rs.getInt(8))
        stOrdEnty.tid_lief_=(rs.getLong(1))
        stOrdEnty.dcNo_=(rs.getInt(5))
        stOrdEnty.lockBy_=(rs.getString(12))
        stOrdEnty.ordArtStatus_=(rs.getString(14))
        if(stOrdEnty.remQty >0)rsltStkOrds.+=(stOrdEnty)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getStkOrdsForSelProjArt() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("getStkOrdsForSelProjArt() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    rsltStkOrds
  }

   /**Get all stock orders of a selected article*/
  def getStkOrdsForSelProj(con :Connection) = {
    var pStmt: PreparedStatement = null
    val rsltStkOrds = ListBuffer[SAAddStOrdRsltEntity]()
    var rs: ResultSet = null
    try {
      val finalStkOrdsForSelProjQry = getStkOrdsForSelProjQry + getClause
      pStmt = con.prepareStatement(finalStkOrdsForSelProjQry)
      log.debug("Existing stock orders for selected article query:" + finalStkOrdsForSelProjQry)
      pStmt.setDate(1, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
      pStmt.setInt(2, filterEnty.projektID)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val ordQty = rs.getFloat(9)
        var grQty = rs.getFloat(10)
        if(rs.wasNull) grQty = Float.NaN
        val distQty = rs.getFloat(11)
        val remQty = (grQty.equals(Float.NaN)) match {
          case true => ordQty - distQty
          case false => grQty - distQty
        }
        val lockBy = rs.getString(12)
        val stOrdEnty = SAAddStOrdRsltEntity(rs.getLong(2), rs.getDate(3), "", ordQty, grQty, distQty, remQty)
        stOrdEnty.projecktArtId_=(rs.getInt(8))
        stOrdEnty.tid_lief_=(rs.getLong(1))
        stOrdEnty.dcNo_=(rs.getInt(5))
        stOrdEnty.lockBy_=(rs.getString(12))
        if(rs.getString(13) != null) stOrdEnty.ordArtStatus_=(rs.getString(13))
        if(stOrdEnty.remQty >0)rsltStkOrds.+=(stOrdEnty)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getStkOrdsForSelProjArt() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("getStkOrdsForSelProjArt() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    rsltStkOrds
  }

   /**Get all Assortment moved articles date of this project */
  def getProjMoveOrdForSelProj(con :Connection) = {
    var pStmt: PreparedStatement = null
    val rsltStkOrds = ListBuffer[SAAddStOrdRsltEntity]()
    var rs: ResultSet = null
    try {
      pStmt = con.prepareStatement(getProjMoveOrdsForSelProjQry)
      log.debug("Existing stock orders for selected article query:" + getProjMoveOrdsForSelProjQry)
      pStmt.setInt(1, filterEnty.projektID)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val stOrdEnty = SAAddStOrdRsltEntity(rs.getLong(1), DateUtil.today, "")
        stOrdEnty.projecktArtId_=(rs.getInt(2))
        stOrdEnty.dcNo_=(rs.getInt(3))
        if(rs.getString(4) != null) stOrdEnty.ordArtStatus_=(rs.getString(4))
        rsltStkOrds.+=(stOrdEnty)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getProjMoveOrdForSelProj() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("getProjMoveOrdForSelProj() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    rsltStkOrds
  }

  /** To get Project Articles price information*/
  def getProjectPriceInfo(con: Connection): HashMap[SATempEntity, Float] = {
    var pStmt: PreparedStatement = null
    val hm = HashMap[SATempEntity, Float]()
    var rs: ResultSet = null
    try {
      pStmt = con.prepareStatement(getPriceInfo)
      log.debug("changed price information :" + getPriceInfo)
      pStmt.setDate(1, DateUtil.toSqlDate(filterEnty.orderDay))
      pStmt.setInt(2, filterEnty.projektID)
      pStmt.setDate(3, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
      // pStmt.setString(4, filterEnty.cutOffTime)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val temp = SATempEntity(ArtVarGeb(rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr")), rs.getInt("lief_nr"))
        hm.+=(temp -> rs.getFloat("preis"))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getProjectPriceInfo() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("getProjectPriceInfo() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    hm
  }
  /** To get Project order status for BBXD orders*/
  def getOrderStatus(status: String): Boolean = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val con = RootApp.datasource.getConnection()
    var result = false
    try {
      val getOrderStatusQry = getStatusQry(status)
      pStmt = con.prepareStatement(getOrderStatusQry)
      log.debug("get Order status Query :" + getOrderStatusQry)
      pStmt.setDate(1, DateUtil.toSqlDate(filterEnty.orderDay))
      pStmt.setDate(2, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
      // pStmt.setString(3, filterEnty.cutOffTime)
      pStmt.setInt(3, filterEnty.projektID)
      pStmt.setString(4, RootAppConstants.BBSU_TYP)
      // pStmt.setString(4, filterEnty.cutOffTime)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        result = if (rs.getInt(1) > 0) true else false
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getOrderStatus() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("getOrderStatus() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    result
  }
  /** To get Project order status for Stock orders*/
  def getPreOrderStatus(): (Boolean, Boolean) = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val con = RootApp.datasource.getConnection()
    var newOrdResult = false
    var newExpResult = false
    try {
      pStmt = con.prepareStatement(getPreNewDistStatusQry)
      log.debug("getPreOrderStatus Query :" + getPreNewDistStatusQry)
      pStmt.setString(1, RootAppConstants.BBST_TYP)
      pStmt.setInt(2, filterEnty.projektID)
      pStmt.setDate(3, DateUtil.toSqlDate(filterEnty.orderDay))
      pStmt.setDate(4, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
      pStmt.setString(5, RootAppConstants.STATUS_NEW)
      pStmt.setString(6, RootAppConstants.STATUS_NEW)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        newOrdResult = if (rs.getString(1) != null && rs.getInt(1) > 0) true else false
      }
      pStmt = con.prepareStatement(getPreExpDistStatusQry)
      log.debug("getPreExpDistStatusQry Query :" + getPreExpDistStatusQry)
      pStmt.setString(1, RootAppConstants.BBST_TYP)
      pStmt.setInt(2, filterEnty.projektID)
      pStmt.setDate(3, DateUtil.toSqlDate(filterEnty.orderDay))
      pStmt.setDate(4, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
      pStmt.setString(5, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORT_PREPARED)
      pStmt.setString(6, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED)
      pStmt.setString(7, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORT_PREPARED)
      pStmt.setString(8, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        newExpResult = if (rs.getString(1) != null && rs.getInt(1) > 0) true else false
      }

    } catch {
      case sqlE: SQLException => {
        log.error("getPreOrderStatus() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("getPreOrderStatus() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    (newOrdResult, newExpResult)
  } // end of getPreOrderStatus

  /**Get store level comments of all DC's*/
  def getArtLvlStrComments(proArtId: Int, dcEnty: ListBuffer[SADCEntity]) = {
    dcEnty.foreach(enty => {
      if (!enty.stores.isEmpty) getStrComments(proArtId, enty.stores)
    })
  }

  /**Get store level comments*/
  def getStrComments(proArtId: Int, strEnty: ListBuffer[SAStoreEntity]) = {
    var rs: ResultSet = null
    var con:Connection=null 
    var strHierlfd = ""
    strEnty.foreach(enty => strHierlfd += (enty.storeHierLfd.toString + ","))
    var pStmtStrComm: PreparedStatement = null
    try {
      con = RootApp.datasource.getConnection()
      if (strHierlfd != null && !strHierlfd.isEmpty() && strHierlfd.size > 1) {
        strHierlfd = strHierlfd.substring(0, strHierlfd.length() - 1)
        pStmtStrComm = con.prepareStatement(StrCommentQuery(strHierlfd))
        pStmtStrComm.setInt(1, filterEnty.puar)
        pStmtStrComm.setDate(2, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
        pStmtStrComm.setDate(3, DateUtil.toSqlDate(filterEnty.orderDay))
        pStmtStrComm.setString(4, filterEnty.cutOffTime)
        pStmtStrComm.setInt(5, proArtId)
        rs = pStmtStrComm.executeQuery()
        while (rs.next()) {
          strEnty.filter(enty => enty.storeHierLfd == rs.getInt(2)).foreach(strenty => {
            strenty.storeComment_=(rs.getString(3))
          })
        } //end of while
      }
    } catch {
      case e: Exception => log.error("SAUtilGlue() => getStrComments()  failed:  " ,e)
    } finally {
      if (rs != null) rs.close()
      if (pStmtStrComm != null) pStmtStrComm.close()
      if (con != null) con.close()
    }
  }
   /**
   * To Unlock stock order for selected user
   */
  def unlockStockOrdersForUser(con:Connection): Int = {
    var result = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug("Query to unlockStockOrdersForUser:" + unlockStockOrdsForUserQry)
      pstmt = con.prepareStatement(unlockStockOrdsForUserQry)
      pstmt.setString(1, UFMUtils.trim(filterEnty.userID, 12))
     result = pstmt.executeUpdate
    } catch {
      case sqlE: SQLException => {
        log.error("unlockStockOrdersForUser is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("unlockStockOrdersForUser is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    } //end of try
    result
  } //end of unlockStockOrdersForUser

  def getIslandStores = {
    val con = RootApp.datasource.getConnection()
    try {
      utilGlue.get.getIslandStores
    } catch {
      case e: Exception => {
        throw new Exception("getIslandStores...")
      }
    } finally {
      if (con != null) con.close()
    }
  }
  
  
  def setStockOrdDetails(saArtList: ListBuffer[SAArticleEntity], StockOrdList: ListBuffer[SAAddStOrdRsltEntity], projMovedStockOrdList: ListBuffer[SAAddStOrdRsltEntity]) = {
    saArtList.foreach(saArtEntity => {
      saArtEntity.dcList.foreach(saArtDcEntity => {
        val artStockList = StockOrdList.filter(stOrdEntity => stOrdEntity.projecktArtId == saArtEntity.proArtId && stOrdEntity.dcNo == saArtDcEntity.dcNo)
        val proMovedArtStockList = projMovedStockOrdList.filter(stOrdEntity => stOrdEntity.projecktArtId == saArtEntity.proArtId && stOrdEntity.dcNo == saArtDcEntity.dcNo)
        val nwStockList = ListBuffer[SAAddStOrdRsltEntity]()
        saArtDcEntity.stockList.foreach(stOrd => if(proMovedArtStockList.map(_.stOrdNo).contains(stOrd.orderNo.toLong) && !artStockList.map(_.stOrdNo).contains(stOrd.orderNo.toLong)) stOrd.ordArtStatus_= (RootAppConstants.STATUS_CLO))
        artStockList.foreach(stEnty => {
          if (!isOrderExists(saArtDcEntity.stockList, stEnty.stOrdNo)) nwStockList.+=(stEnty) else {
            val enty = saArtDcEntity.stockList.filter(_.orderNo.toLong == stEnty.stOrdNo).head
            if (enty.changeType == StateChangeType.NONE) { enty.goodsReceivedQuantity_=(stEnty.goodsRec); enty.remainingQuantity_=(stEnty.remQty); enty.tempRemainingQuantity_=(stEnty.remQty);enty.ordArtStatus_= (stEnty.ordArtStatus) }
          }
        })
        saArtDcEntity.nwStockList.++=(nwStockList.filter(_.ordArtStatus != RootAppConstants.STATUS_CLO ))
      })
    })

  }
  
  
  def setPalatFactor(saArtList: ListBuffer[SAArticleEntity])={
     val supNameMap = HashMap[(ArtVarGeb,Int), String]()
     val list=saArtList.map(ele=>(ele.avg,ele.supplierList.map(_.supplierNo)))
     list.foreach{ aEle=>
       aEle._2.foreach{mEle=>
       val pal =palSAFactorService.getPalFactor(aEle._1,  mEle.toString) 
       supNameMap.+=((aEle._1,mEle)->pal)
       }			 
 }     
      saArtList.foreach(saArtEntity => {
      saArtEntity.supplierList.foreach(saArtDcEntity => {   
        val pal=supNameMap.get(saArtEntity.avg,saArtDcEntity.supplierNo).getOrElse("")
        saArtDcEntity.palFactor=if(pal.equals("") || pal.equals("0"))"" else pal
         if( saArtDcEntity.palFactor !=null && !saArtDcEntity.palFactor.equals("") && !saArtDcEntity.palFactor.equals("0")  ){
         val tup= UFMUtils.getPrePalNPosPalFactor(if(saArtDcEntity.palFactor!=null && !saArtDcEntity.palFactor.equals(""))saArtDcEntity.palFactor.toInt else 0,saArtDcEntity.orderQuantity)//    
        saArtDcEntity.prevPal=tup._1.toString
        saArtDcEntity.nextPal=tup._2.toString
         }
      })
      })
      saArtList.foreach(saArtEntity => {
      saArtEntity.dcList.foreach(saArtDcEntity => {
        
        saArtDcEntity.supplierList.foreach { sa =>  
          val pal=supNameMap.get(saArtEntity.avg,sa.supplierNo).getOrElse("")
          sa.palFactor=if(pal.equals("")|| pal.equals("0"))"" else pal
          if( sa.palFactor!=null && !sa.palFactor.equals("") && !sa.palFactor.equals("0")  ){
           val tup= UFMUtils.getPrePalNPosPalFactor(if(sa.palFactor!=null && !sa.palFactor.equals(""))sa.palFactor.toInt else 0,sa.orderQuantity)//    
        sa.prevPal=tup._1.toString
        sa.nextPal=tup._2.toString
          }
          
          }
      })
      
      })
    
  }
  
   def isOrderExists(lbStockOrderEnty: ListBuffer[SAOrderEntity], orderNo: Long): Boolean = {
    lbStockOrderEnty.filter(_.orderNo.toLong == orderNo).size > 0
  }

   /*To get DChierlfd */
   
  def getDcHierlfd(dcNr: Int, con: Connection): Int = {
    var dcHierlfd = 0
    var prst: PreparedStatement = null
    try {
      prst = con.prepareStatement(dcHierLfdQury)
      prst.setInt(1, dcNr)
      val rs = prst.executeQuery()
      if (rs.next) {
        dcHierlfd = rs.getInt("hier_lfd_dc")
      }
    } catch {
      case e: Exception       => log.debug("getDcHierlfd failed: ", e)
      case sqle: SQLException => log.debug("getDchierlfd failed: ", sqle)
    } finally {
      if (prst != null) prst.close()
    }
    dcHierlfd
  }// end of getDcHierlfd
  
  /*where condition*/
   def getClause(): StringBuffer = {
    var queryString = new StringBuffer()
    RootApp.considerOnlyGRE(filterEnty.puar) match {
      case true  => queryString.append("AND stock_art.artikel_status ='GRE' ORDER BY stock.bestell_nr")
      case false => queryString.append(" AND (UPPER(stock_art.artikel_status) != 'CLO' OR stock_art.artikel_status IS NULL)  ORDER BY stock.bestell_nr")
    }
    queryString
  }// end of getClause
   
   val dcHierLfdQury = "select hier_lfd_dc from LI_HIER_KOND_PFL_REST_DAT  where lief_nr=?"
   
  def getPriceInfo = {
    val cutoffCond = if (filterEnty.cutOffTime == "1" || filterEnty.cutOffTime == "2") "AND erste_zweite_lief_kz =" + filterEnty.cutOffTime else "AND erste_zweite_lief_kz in(1,2)"
    val getPriceInfo = """
					 SELECT   lief_nr, art_nr, var, gebi_nr, MAX (ek_preis_eur) preis
		  				FROM (SELECT tid, art_nr, var, gebi_nr, ek_preis_eur,
                 		RANK () OVER (PARTITION BY tid, art_nr, var, gebi_nr ORDER BY letz_aend_dat) rnk
					      FROM zb_lief_bestellung
					           WHERE tid IN (
					                  SELECT tid
					                    FROM zb_bestellung
					                   WHERE bestell_dat = TRUNC (?)
					                     AND bestell_typ = 'BBSU'
					                     AND projekt_xd_id = ?
					                     AND liefer_dat = TRUNC (?)""" + cutoffCond +
      """AND ek_preis_eur IS NOT NULL)) a,
					         zb_bestellung b
					   WHERE a.rnk = 1 AND b.tid = a.tid
					GROUP BY lief_nr, art_nr, var, gebi_nr
                   """
    getPriceInfo
  }
   
  /*
   * set BUBP Permanent Status: UFM-457
   */
  def setBUBPPermValue(puar: Int, params: SAOrderEntity, con: Connection) = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug("Query to set BUBP Permanent Value:" + bubpPermQry)

      pstmt = con.prepareStatement(bubpPermQry)
      pstmt.setInt(1, puar)
      rs = pstmt.executeQuery()
      while (rs.next) {
        val bpp_value = rs.getInt("BUBP_Perm")
        val btc_value = rs.getInt("BUBP_To_CB")
        bpp_value match {
          case 1 => params.setBUBPPerm_=(true)
          case _ => params.setBUBPPerm_=(false)
        }
        btc_value match {
          case 1 => params.setBUBPToCB_=(true)
          case _ => params.setBUBPToCB_=(false)
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("setBUBPPermValue Failed: ", sqlE)
      }
      case e: Throwable => {
        log.error(" Failed to run setBUBPPermValue ", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of finally 
  } //end of setBUBPPermValue
  
   def getPalFactor(avg: ArtVarGeb, suppNo: String):String = {
    var conn:Connection=null
    var prst: PreparedStatement = null
    var result = ""
    var rs:ResultSet=null
    try {
      conn = RootApp.datasource.getConnection;
      prst = conn.prepareStatement(PAL_FAKT_QUERY)

      prst.setInt(1, avg.artNo.toInt)
      prst.setInt(2, avg.varNo.toInt)
      prst.setInt(3, avg.gebNo.toInt)
      prst.setInt(4, suppNo.toInt)
      // println(prst.toString());
       rs = prst.executeQuery()
      if (rs.next()) {
        result = rs.getInt("pal_faktor").toString
      } 
     else {

        prst = conn.prepareStatement(PAL_FAKT_ART_QUERY)

        prst.setInt(1, avg.artNo.toInt)
        prst.setInt(2, avg.varNo.toInt)
        prst.setInt(3, avg.gebNo.toInt)       
        // println(prst.toString());
        val rs = prst.executeQuery()
        if (rs.next()) {
          result = rs.getInt("pal_faktor").toString
        } else {
          prst = conn.prepareStatement(MMS_PAL_FAKT_QUERY)
          prst.setInt(1, avg.artNo.toInt)
          prst.setInt(2, avg.gebNo.toInt)
          val rs = prst.executeQuery()
          while (rs.next()) {
            result = rs.getInt("inh_vk_pal").toString
          }
        }
       }
    } catch {
      case sqlE: SQLException => {
        log.error("load pal factor  failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("load pal factor  failed:" ,e)
        throw e
      }
    } finally {
       if (rs != null) rs.close()
      if (prst != null) prst.close()
      if(conn !=null)conn.close()
    } //end of try
    result
   }


  //SQl QUERIES // 
 
  val getExpControlId = """
      SELECT t_export_steuerung_xd_id as ecId, status
             FROM ZB_t_export_steuerung_xd 
             WHERE liefer_dat = ?
             AND bestell_dat= ?
             AND exp_typ = ?
             AND erste_zweite_lief_kz = ?
             AND vl_hier_lfd = ?
             AND project_xd_id = ? 
                         AND exp_nr  """+
                        ( filterEnty.storeGroupID.nonEmpty match {
        case true =>  "= "+filterEnty.storeGroupID.get
        case _ =>  "is null"
      })
  val getStkOrdsForSelProjArtQry =
    """
    SELECT DISTINCT 
            stock.tid, 
            stock.bestell_nr, 
            stock.liefer_dat, 
            stock.lief_nr, 
            stock.lager_lief_nr, 
            stock.bestell_status, 
            stock_art.vorbest_art_xd_id, 
            stock_art.projektartikel_xd_id, 
            stock_art.bestell_menge, 
            stock_art.liefer_menge, 
            stock_art.verteilte_menge, 
            stock_art.pers_nr_sperr, 
            li.match_name,
            stock_art.artikel_status  
     FROM zb_bestellung stock, zb_lief_bestellung stock_art , li_lieferant li 
     WHERE stock.tid = stock_art.tid 
     AND stock.bestell_typ = 'STOC' 
     AND stock.bestell_status = 'EXP' 
     AND NVL(Stock_art.bestell_typ,'DUMMY')='STOC'
     AND stock.liefer_dat <= TRUNC(?) 
     AND stock.lief_nr = li.lief_nr 
    -- AND (UPPER(stock_art.artikel_status) != 'CLO' OR stock_art.artikel_status IS NULL) 
     AND ((NVL(stock_art.verteilte_menge,0) < NVL(stock_art.bestell_menge,0) 
     AND NVL(stock_art.liefer_menge,0) = 0)  OR (NVL(stock_art.verteilte_menge,0) < NVL(stock_art.liefer_menge,0) 
     AND NVL(stock_art.liefer_menge,0) > 0)) 
     AND stock_art.projektartikel_xd_id = ?
     AND stock.lager_lief_nr = ?
     -- ORDER BY stock.bestell_nr
    """

   val getStkOrdsForSelProjQry =
    """
    SELECT DISTINCT 
            stock.tid, 
            stock.bestell_nr, 
            stock.liefer_dat, 
            stock.lief_nr, 
            stock.lager_lief_nr, 
            stock.bestell_status, 
            stock_art.vorbest_art_xd_id, 
            stock_art.projektartikel_xd_id, 
            stock_art.bestell_menge, 
            stock_art.liefer_menge, 
            stock_art.verteilte_menge, 
            stock_art.pers_nr_sperr,
            stock_art.artikel_status  
     FROM zb_bestellung stock, zb_lief_bestellung stock_art
     WHERE stock.tid = stock_art.tid 
     AND stock.bestell_typ = 'STOC' 
     AND stock.bestell_status = 'EXP' 
     AND stock.liefer_dat <= TRUNC(?) 
    -- AND (UPPER(stock_art.artikel_status) != 'CLO' OR stock_art.artikel_status IS NULL) 
     AND ((NVL(stock_art.verteilte_menge,0) < NVL(stock_art.bestell_menge,0) 
     AND NVL(stock_art.liefer_menge,0) = 0)  OR (NVL(stock_art.verteilte_menge,0) < NVL(stock_art.liefer_menge,0) 
     AND NVL(stock_art.liefer_menge,0) > 0)) 
     AND stock.projekt_xd_id = ?
     -- ORDER BY stock.bestell_nr
    """

    val getProjMoveOrdsForSelProjQry =
    """
   select distinct zb.bestell_nr, zlb.projektartikel_xd_id, zb.lager_lief_nr,zlb.artikel_status                              
                from   zb_bestellung zb  
                  ,zb_lief_bestellung zlb 
                  ,zb_lief_bestellung move
                  where 1=1
                  and zlb.bestell_nr=move.vorbest_xd_id
                  and zlb.bestell_typ='STOC'
                  and zlb.artikel_status ='CLO'
                  and zb.tid=zlb.tid
                  and zb.projekt_xd_id = ?
    """
    
  val stkOrdsForSelProjArtExistsQry = """
							    SELECT DISTINCT count(*)
							     FROM 
							     zb_bestellung stock, 
							     zb_lief_bestellung stock_art 
							     WHERE stock.tid = stock_art.tid 
							     AND stock.bestell_typ = 'STOC' 
							     AND stock.bestell_status = 'EXP' 
							     AND stock.liefer_dat <= TRUNC(?) 
							    -- AND (UPPER(stock_art.artikel_status) != 'CLO' OR stock_art.artikel_status IS NULL) 
							     AND ((NVL(stock_art.verteilte_menge,0) < NVL(stock_art.bestell_menge,0) 
							     AND NVL(stock_art.liefer_menge,0) = 0)  OR (NVL(stock_art.verteilte_menge,0) < NVL(stock_art.liefer_menge,0) 
							     AND NVL(stock_art.liefer_menge,0) > 0))
							     AND stock_art.projektartikel_xd_id = ?
							     AND stock.lager_lief_nr = ? 
							    """
  
   val stkOrdsForSelProjArtExistsQryWhereClause = if(RootApp.considerOnlyGRE(filterEnty.puar)) "AND stock_art.artikel_status='GRE'" else "AND (UPPER(stock_art.artikel_status) != 'CLO' OR stock_art.artikel_status IS NULL)"
  
  def qry4ArtInfo(proArtId: Long = 0,check:Boolean) = {
    val qry4ArtInfo = """
		  		SELECT
					o.bestell_typ ordType, 
					s.bestell_typ salesType, 
					sa.art_nr art, 
					sa.var var , 
					sa.gebi_nr gebi,
					sa.subsys_art_nr subSys, 
					sa.projektartikel_xd_id projArtId,
				    o.lief_nr supplierNo,
					o.bestell_nr ordNo,
					s.lager_lief_nr dcNo, 
					b.bkz sid, 
		  			b.bname stName,
					s.hier_lfd stHierLfd, 
					s.bestell_dat ordDate, 
					s.liefer_dat delDate, 
					sa.tid tid, 
					sa.tid_lief tid_lief,
			        NVL(sa.soll_menge_1,0) soll_menge_1,
					--NVL(sa.soll_menge_2,0) soll_menge_2,
					--NVL(sa.soll_menge_3,0) soll_menge_3,
					--NVL(sa.soll_menge_4,0) soll_menge_4,
		  			NVL(sa.akt_menge_1,0) akt_menge_1, 
					--NVL(sa.akt_menge_2,0) akt_menge_2, 
					--NVL(sa.akt_menge_3,0) akt_menge_3, 
					--NVL(sa.akt_menge_4,0) akt_menge_4,
			        sa.status_export_store expStore, 
					sa.status_export_mdls expMdls, 
					sa.markt_bestell_nr_1 stOrdNr1,
    				sa.markt_bestell_pos_1 stOrdPosNr1,
			        null dsdRef,
					sa.miab_menge dcMoq,
					sa.vielfach_kz dcOrderFactor,
    				o.bestell_status status,
    				sa.verteil_kz as fixed ,
            pa.IBC_KZ as IBC_KZ
			  FROM zb_bestellung s,
			       zb_bkz_verteilung sa,
			       zb_bestellung o,
			       rt_bkz2 b,
			       zb_projektartikel_xd pa
			 WHERE s.tid = sa.tid
			   AND o.tid(+) = sa.tid_lief
			   AND b.hier_lfd = s.hier_lfd
    		   AND s.bestell_typ = 'BBST'
			   AND TRUNC (sysdate) BETWEEN b.gueltig_ab AND b.gueltig_bis
			   AND sa.projektartikel_xd_id = pa.projektartikel_xd_id 
			   AND pa.projekt_xd_id = ?
			   AND s.bestell_dat = ?                       
			   AND s.liefer_dat = ?   """ + filterEnty.getWhereClause(false, proArtId,check) +
         """ UNION ALL
			-- DSD data from 2 tables
			SELECT 
					o.bestell_typ ordType, 
					o.bestell_typ salesType,
					oa.art_nr art, 
					oa.var var, 
					oa.gebi_nr gebi, 
					oa.subsys_art_nr subSys,
					oa.projektartikel_xd_id projArtId,
			        o.lief_nr supplierNo, 
					o.bestell_nr ordNo, 
					o.lager_lief_nr dcNo,
					b.bkz sid, 
		  			b.bname stName,
					o.hier_lfd stHierLfd, 
					o.bestell_dat ordDate,
					o.liefer_dat delDate, 
					oa.tid tid,
					NULL tid_lief, 
				    0 soll_menge_1,
					--0 soll_menge_2,
					--0 soll_menge_3,
					--0 soll_menge_4,
			   		NVL(oa.soll_menge ,0) akt_menge_1,
					--0 akt_menge_2,
					--0 akt_menge_3, 
					--0 akt_menge_4, 
				    o.bestell_status expStore, --DSD status
					NULL expMdls, 
					0 stOrdNr1,
			   		0 stOrdPosNr1,
			        oa.markt_bestell_art_xd_id  dsdRef, 
				   null dcMoq,
				   null dcOrderFactor,
			   	   o.bestell_status status,
			   	   0 as fixed ,
             0 as IBC_KZ
			  FROM zb_bestellung o,
			       zb_lief_bestellung oa,
			       zb_projektartikel_xd pa,
			       zb_projekte_xd pro,
			       zb_rt_bkz2_view b			   
			 WHERE 1 = 1
			   AND o.tid = oa.tid
			   AND o.bestell_typ = 'DSD'
			   AND b.hier_lfd = o.hier_lfd
			   AND TRUNC (sysdate) BETWEEN b.gueltig_ab AND b.gueltig_bis
			   AND pa.projekt_xd_id = pro.projekt_xd_id
			   AND pa.projektartikel_xd_id = oa.projektartikel_xd_id
			   AND oa.markt_bestell_art_xd_id IS NOT NULL
			   AND TRUNC (o.bestell_dat) =  ?
			   AND TRUNC (o.liefer_dat) = ?			    
			   AND pro.projekt_xd_id  = ? """ + filterEnty.getWhereClause(true, proArtId,check)
    qry4ArtInfo
  }

  
  
  def qry4ArtInfoSuppQuery(proArtId: Long = 0, check: Boolean) = {
    val qry4ArtInfo = """ insert into zb_temp_artvargebi
          SELECT
          distinct
          sa.art_nr art, 
          sa.var var , 
          sa.gebi_nr gebi
                  FROM zb_bestellung s,
             zb_bkz_verteilung sa,
             zb_bestellung o,
             rt_bkz2 b,
             zb_projektartikel_xd pa
       WHERE s.tid = sa.tid
         AND o.tid(+) = sa.tid_lief
         AND b.hier_lfd = s.hier_lfd
           AND s.bestell_typ = 'BBST'
         AND TRUNC (sysdate) BETWEEN b.gueltig_ab AND b.gueltig_bis
         AND sa.projektartikel_xd_id = pa.projektartikel_xd_id 
         AND pa.projekt_xd_id = ?
         AND s.bestell_dat = ?                       
         AND s.liefer_dat = ?   """ + filterEnty.getWhereClause(false, proArtId,check) + """ UNION ALL
      -- DSD data from 2 tables
      SELECT 
          
          oa.art_nr art, 
          oa.var var, 
          oa.gebi_nr gebi
          
        FROM zb_bestellung o,
             zb_lief_bestellung oa,
             zb_projektartikel_xd pa,
             zb_projekte_xd pro,
             zb_rt_bkz2_view b         
       WHERE 1 = 1
         AND o.tid = oa.tid
         AND o.bestell_typ = 'DSD'
         AND b.hier_lfd = o.hier_lfd
         AND TRUNC (sysdate) BETWEEN b.gueltig_ab AND b.gueltig_bis
         AND pa.projekt_xd_id = pro.projekt_xd_id
         AND pa.projektartikel_xd_id = oa.projektartikel_xd_id
         AND oa.markt_bestell_art_xd_id IS NOT NULL
         AND TRUNC (o.bestell_dat) =  ?
         AND TRUNC (o.liefer_dat) = ?         
         AND pro.projekt_xd_id  = ? """ + filterEnty.getWhereClause(true, proArtId,check)
    qry4ArtInfo
  }
  
  
  
  /**
   * Missing article info from zb_artikel_view table
   */
  val artInfoQry = """
  SELECT distinct
						  art.art_bez as artDesc 
						 ,art.gebi content_bundle 
						 ,art.sg_nummer  sgNr
    					 ,art.sorten_text || art.groessen_text as varDesc
						,art.sorten_text sorttext
			            ,art.groessen_text sizetext
           FROM zb_artikel_view art, zb_projektartikel_xd pa
                 WHERE     1 = 1
						and art.art_nr  = ?
						and art.var     = ?
						and art.gebi_nr = ?
              AND pa.art_nr = art.art_nr
              AND pa.var = art.var
              AND pa.gebi_nr = art.gebi_nr
    					and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
          				and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
          				and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
	  				"""

  /**
   * TO get bubp price
   */
  val tempCalcBUBPQuery = """
  					insert into zb_t_temp_common (init_param_1, --artNr
    											init_param_2,	--var
    											init_param_3,	--suplNr
    											init_param_4,	--BUBP_Euros
    											init_param_5,	--BUBP_Ukz
    											DAT_PARAM_1,	--OrderedDate
    											DAT_PARAM_2)	--DelievredDate
  										(select ma.art_nr		
										      ,ma.var 
										      ,ma.lief_nr
										      ,ma.stgrp_eur
							    			  ,ma.stgrp_ukz
										      ,ma.gueltig_ab
										      ,ma.gueltig_bis
										from  ma_var_lief_dat ma ,zb_temp_artvargebi tmp
											where 1               = 1   
									  		and ma.art_nr       = tmp.art_nr
											and ma.var          = tmp.var)
						"""

  /**
   * TO get bubp param
   */
  val defBUBPParamQuery = """
			      	SELECT to_number( text )  as bubpDefParam
			          FROM li_text
			         WHERE module  = 'LM501F11'
			           AND arg1    = 'DEFAULT_BUBP'
			           AND lang_id = 'GER'
			           AND ROWNUM  = 1
	  					"""

  def getStatusQry(status: String) = {
    val cuttoffCond = if (filterEnty.cutOffTime == "1" || filterEnty.cutOffTime == "2") "AND best.erste_zweite_lief_kz =" + filterEnty.cutOffTime else ""
    val stGrpClause = filterEnty.storeGroupID.isDefined match {
      case true  => " and best.status = '" + filterEnty.storeGroupID.get + "' "
      case false => " and best.status is Null "
    }   
      
    """ select  count(best.bestell_status) 
				    	from zb_bestellung  best, zb_bkz_verteilung bkz
				    		where   bkz.tid_lief = best.tid
							and  best.bestell_dat = trunc(?) 
							and best.liefer_dat = trunc(?) 
							""" + cuttoffCond + """
							and  best.projekt_xd_id = ?  
							and best.bestell_typ = ? 
							and best.bestell_status in (""" + status + """)
							""" + stGrpClause + """
							and ( bkz.akt_menge_1 + bkz.akt_menge_2+bkz.akt_menge_3+bkz.akt_menge_4) > 0 """
  }

  def getPreNewDistStatusQry = {
    val cuttoffCond = if (filterEnty.cutOffTime == "1" || filterEnty.cutOffTime == "2") "AND distributionOrder.erste_zweite_lief_kz =" + filterEnty.cutOffTime else ""
    """ SELECT COUNT(*) FROM ( 						 
			 SELECT distributionArticle.tid
			 FROM 
			 ZB_BKZ_VERTEILUNG distributionArticle, 
			 ZB_BESTELLUNG distributionOrder, 
			 ZB_PROJEKTARTIKEL_XD projectArticle,
    		 zb_bestellung stoc
			 WHERE 
			 distributionOrder.tid = distributionArticle.tid 
		     AND distributionArticle.tid_lief = stoc.tid
		     AND stoc.bestell_typ = 'STOC'
			 AND projectArticle.projektartikel_xd_id = distributionArticle.projektartikel_xd_id 
			 AND distributionOrder.bestell_typ = ?
			 AND projectArticle.projekt_xd_id = ?
			 AND TRUNC(distributionOrder.bestell_dat) = TRUNC(?) 
			 AND TRUNC(distributionOrder.liefer_dat) = TRUNC(?) """ + cuttoffCond + """
			 AND (distributionArticle.status_export_store IN (?) 
			 AND distributionArticle.status_export_mdls IN (?))
			 )"""
  }

  def getPreExpDistStatusQry = {
    val cuttoffCond = if (filterEnty.cutOffTime == "1" || filterEnty.cutOffTime == "2") "AND distributionOrder.erste_zweite_lief_kz =" + filterEnty.cutOffTime else ""
    """ SELECT COUNT(*) FROM ( 						 
			 SELECT distributionArticle.tid
			 FROM 
			 ZB_BKZ_VERTEILUNG distributionArticle, 
			 ZB_BESTELLUNG distributionOrder, 
			 ZB_PROJEKTARTIKEL_XD projectArticle,
    		 zb_bestellung stoc
			 WHERE 
			 distributionOrder.tid = distributionArticle.tid
    		 AND distributionArticle.tid_lief = stoc.tid
		     AND stoc.bestell_typ = 'STOC'
			 AND projectArticle.projektartikel_xd_id = distributionArticle.projektartikel_xd_id 
			 AND distributionOrder.bestell_typ = ?
			 AND projectArticle.projekt_xd_id = ?
			 AND TRUNC(distributionOrder.bestell_dat) = TRUNC(?) 
			 AND TRUNC(distributionOrder.liefer_dat) = TRUNC(?) """ + cuttoffCond + """
			 AND (distributionArticle.status_export_store IN (?, ?) 
			 OR distributionArticle.status_export_mdls IN (?, ?))
			 )"""
  }

  /** To get Store Comments */
  def StrCommentQuery(strHierlfd: String): String = {
    val strCommentQuery = """
					select  distinct storeOrdArt.PROJEKTARTIKEL_XD_ID as projArt,
									  storeOrd.hier_lfd as hier_lfd,
									  storeOrdArt.kommentar as comments 
									 from
									  ZB_T_MARKT_BEST_TEMP_ART_XD storeOrdArt,
									  ZB_T_MARKT_BEST_TEMP_XD storeOrd 
									 where 
									      storeOrd.MARKT_BEST_TEMP_XD_ID=storeOrdArt.MARKT_BEST_TEMP_XD_ID
									  and storeOrd.eksg=?
									  and trunc(storeOrdArt.liefer_dat)=trunc(?) 
									  and trunc(storeOrd.bestell_dat)=trunc(?) 
									  and storeOrd.best_ende_zeit=?
    								  and storeordart.projektartikel_xd_id = ?
									  and storeOrd.hier_lfd in (""" + strHierlfd + """)
									  and storeOrdArt.soll_menge > 0 
									  and storeOrdArt.kommentar is not null
    """
    strCommentQuery
  }
 val  unlockStockOrdsForUserQry = """ UPDATE zb_lief_bestellung stock_art SET stock_art.pers_nr_sperr = null WHERE stock_art.pers_nr_sperr = ? """
   
 val bubpPermQry = """ 
      select nvl(PERM_PREIS_KZ,0) BUBP_Perm, nvl(kz_ek_preis_pflege,0) BUBP_To_CB
        from zb_eksg_xd 
        where eksg = ?
   """ 
 val PAL_FAKT_QUERY = "select pal_faktor from zb_palfaktor where art_nr = ? and var = ? and gebi_nr = ? and lief_nr = ?"
 val PAL_FAKT_ART_QUERY = "select pal_faktor from zb_palfaktor where art_nr = ? and var = ? and gebi_nr = ? and lief_nr is null"
 val MMS_PAL_FAKT_QUERY = "  select inh_vk_pal from ma_gebi_ww_dat where art_nr = ? and gebi_nr = ?"


} //End of SAReadGlue