
package net.metrosystems.ufm.storequantities.entity

import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.text.SimpleDateFormat
import scala.annotation.serializable
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.future
import scala.math.BigDecimal.double2bigDecimal
import java.util.{Date, TimeZone}
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import net.metrosystems.ufm.common.util.ArticleAdditionalInfoUtil
import net.metrosystems.ufm.common.util.ArticlePromotionEntity
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.common.masterdata.{ArticleInfoEntity, StoreInfoEntity}
import net.metrosystems.ufm.common.util.{ArticleAdditionalInfoUtil, ArticlePromotionEntity, UFMUtils}
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.ufm.dsd.entity.DSDOrdEntity
import net.metrosystems.ufm.dsd.entity.DSDOrdInsUpdGlue
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import net.metrosystems.ufm.storequantities.StoreQtyWebservice
import net.metrosystems.ufm.supplierassignment.entity.SAUtilGlue
import net.metrosystems.ufm.storequantities.StockDetails
import akka.routing.RoundRobinRouter
import akka.actor.Props
import akka.routing.Broadcast
import akka.actor.PoisonPill
import java.time.Instant

@serializable
class StoreQtyGlue extends DBGlue[StoreQtyArticleEntity] {

  def defaultMapping = (rs: ResultSet) => new StoreQtyArticleEntity(
    rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"), rs.getInt("sortGrp"), rs.getInt("subSysNr"), "", "", 0, 0L, 0L)
  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head
  def save() = {}
  def save(entitiy: StoreQtyArticleEntity) = {}
  def update(entity: StoreQtyArticleEntity) = {}
  val dateFormat = DateUtil.dateFormat
  val sqInsUpdGlue = new StoreQtyInsUpdGlue()
  val WHOAMI = "WHOAMI"
  val ONE = 1
  val TWO = 2
  val FIN = "FIN"
  var ufoAttrInfoList = HashMap[ArtVarGeb, (ListBuffer[SQSalesInfoEntity], SQMoveHistoryEntity, SQAdlOrderInfoEntity)]()
  /*IM22116318 promotion will be shown in promotion list while promotion is not active .. code changes*/
  var promoArtEntityList = ListBuffer[ArticlePromotionEntity]()
  
  val df = new SimpleDateFormat("dd.MM.yyyy")
  def today =df.parse(df.format(new Date()))
  val dfMoive = new SimpleDateFormat("yyyyMMdd")
  val currentDate = new Date()
  
  lazy val isMovieEnable = RootApp.considerMovieService

  /*
   * Get all store quantities  articles
   */
  def getSQOrdEntities(params: StoreQtySelectedFilterEntity = null, userId: String, hmPrices: HashMap[ArtVarGeb, (Float, Boolean, Float, Float, Float, Float, String, String, String, Boolean, Int, Float, Float, Float)] = null, isFromRefresh: Boolean = false): (HashMap[ArtVarGeb, StoreQtyArticleEntity], HashMap[Int, SQSGSalesInfoEntity]) = {
    var hmSQArtEntities = new scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity]
    var hmFilterdArtMD = new HashMap[ArtVarGeb, ArticleInfoEntity]
    var hmSQSGEntities = HashMap[Int, SQSGSalesInfoEntity]()
    var con: Connection = null
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]

    try {
      log.info(" USER [ " + params.loggedInUserID + " ]  STORE  [" + params.sid + "]  Start: getSQOrdEntities() "); val startTime = DateUtil.getLogTime

      /*Get DB connection*/
      con = RootApp.datasource.getConnection()
      con.setAutoCommit(false)
      /*
		   * Get the In Memory Article Information
		   */
      try {
        articleMD = RootApp.proxyMD.getArticleInfoMap()
      } catch {
        case e: Exception => {
          throw new Exception("  In memory data not loaded.Please contact Administrator...")
        }
      }
      /*Get the filtered Articles from the Master Data cache Object*/
      log.info("Start getFilterArticleInfo ...Call=> " + System.currentTimeMillis())
      hmFilterdArtMD = getFilterArticleInfo(params, articleMD)
      log.info("Start getFilterArticleInfo ...Call=> " + System.currentTimeMillis())

      log.info("==============================================================================")
      log.info(" In Memory Article  size:" + hmFilterdArtMD.toList.size)
      log.info("==============================================================================")

      /*Get the store  order artikel entities as hash map*/
      log.info("Start getStoreArtEntities ...Call=> " + System.currentTimeMillis())
      if (hmFilterdArtMD.size > 0 ||(hmFilterdArtMD.size ==0 && params.blockArtList!= null && params.blockArtList.equals("Yes") )) hmSQArtEntities = getStoreArtEntities(params, hmFilterdArtMD, con)
      log.info("End getStoreArtEntities ...Call=> " + System.currentTimeMillis())
       /* filter the articles based on the flowtype */
      if ((params.flowType != null && !params.flowType.equals("") && params.flowType == RootAppConstants.BBXD_TYP) && ((hmFilterdArtMD.size > 0))) {
        hmSQArtEntities = hmSQArtEntities.filter(_._2.flowType == params.flowType)
      }
      /* filter the articles based on the flowtype */
      if ((params.flowType != null && !params.flowType.equals("") && params.flowType == RootAppConstants.DSD_TYP) && ((hmFilterdArtMD.size > 0))) {
  
        hmSQArtEntities = hmSQArtEntities.filter(_._2.flowType == params.flowType)
      }
       /* setting the Sku id if the sku id is missing  */
      if(hmSQArtEntities.size > 0 && hmSQArtEntities.filter(_._2.skuBdl ==0).size >0 ){
        setSkuId(params,hmSQArtEntities)
      }      
       /*to get stock details from MOVIE Application through Webservice call...*/
      if ((isMovieEnable) && (hmSQArtEntities.size > 0) && (params.sid != null && !params.sid.isEmpty())) 
      {
       log.info("Actors processing start time:" + System.currentTimeMillis())
       val sid = params.sid.split("-")(0).trim()
        val nrInstance = RootApp.nrOfMovieActors
       //Formatting the startDate & endDate
        val(startDate,  endDate) = (params.ordDay != null) match {
        case true => (dfMoive.format(params.ordDay), dfMoive.format(DateUtil.getShiftedDay(params.ordDay, 30)))
        case false => (dfMoive.format(currentDate), dfMoive.format(DateUtil.getShiftedDay(currentDate, 30)))
      }
       if(RootApp.considerMovieIdam.equalsIgnoreCase("J")){
       var (token, tokenExpiryTime) = RootApp.glue.requestToken()
       val bufferSeconds = 60
       val roundRobinRouter =  RootApp.system.actorOf(Props[StockDetails].withRouter(RoundRobinRouter(nrInstance)))
       hmSQArtEntities.grouped(40).foreach{ele =>
         if (Instant.now().isAfter(tokenExpiryTime.minusSeconds(bufferSeconds))) {
          val (newToken, newExpiry) = RootApp.glue.requestToken()
          token = newToken
          tokenExpiryTime = newExpiry
           }
         roundRobinRouter ! (ele, sid, startDate, endDate, dfMoive.format(currentDate),token)   
       }
       
       hmSQArtEntities.filter(fEle=>fEle._2.salesBdl!=fEle._2.skuBdl).grouped(40).foreach{ele =>
         if (Instant.now().isAfter(tokenExpiryTime.minusSeconds(bufferSeconds))) {
          val (newToken, newExpiry) = RootApp.glue.requestToken()
          token = newToken
          tokenExpiryTime = newExpiry
          }
         roundRobinRouter ! (ele, sid, startDate, endDate, dfMoive.format(currentDate),true,token)   
       }
       roundRobinRouter ! Broadcast(PoisonPill)
      }
       else{
       val roundRobinRouter =  RootApp.system.actorOf(Props[StockDetails].withRouter(RoundRobinRouter(nrInstance)))
       hmSQArtEntities.grouped(40).foreach{ele =>
         roundRobinRouter ! (ele, sid, startDate, endDate, dfMoive.format(currentDate), "")   
       }
       
       hmSQArtEntities.filter(fEle=>fEle._2.salesBdl!=fEle._2.skuBdl).grouped(40).foreach{ele =>
         
         roundRobinRouter ! (ele, sid, startDate, endDate, dfMoive.format(currentDate),true, "")   
       }
       roundRobinRouter ! Broadcast(PoisonPill)
      }
      }
      /* set cot1 and cot2 to article entity which are defined at assortment level*/
      log.info("Start setCotTimes ...Call=> " + System.currentTimeMillis())
      if (hmSQArtEntities.size > 0) setCotTimes(params, hmSQArtEntities, con)
    
      log.info("End setCotTimes ...  Call=> " + System.currentTimeMillis())
      if(params.isExactcot== false){
       if (params.cot != null && !params.cot.equals(""))
       hmSQArtEntities = hmSQArtEntities.filter(_._2.isFromNightRunNot == true).++:(hmSQArtEntities.filter(ele => ele._2.isFromNightRunNot==false && (ele._2.cot1 <= params.cot.take(5) || ele._2.cot2 <= params.cot.take(5))))
       
      }
       else{
      if (params.cot != null && !params.cot.equals("")) 
       hmSQArtEntities = hmSQArtEntities.filter(_._2.isFromNightRunNot == true).++:(hmSQArtEntities.filter(ele => ele._2.isFromNightRunNot==false && (ele._2.cot1 == params.cot.take(5) || ele._2.cot2 == params.cot.take(5))))
        }
      log.info("Start setDCInfo ...Call=> " + System.currentTimeMillis())
      /*set the DC name */
      if (hmSQArtEntities.size > 0) setDCInfo(params, hmSQArtEntities)
      log.info("End setDCInfo ...  Call=> " + System.currentTimeMillis())

      /**
       * QC18406: If  the value is J then article(s) with ( ma_nww_hier_var_geb_lief_dt.beschaf_kz=7 )will not be shown in store quantity screen
       * If  the value is N then article(s) with ( ma_nww_hier_var_geb_lief_dt.beschaf_kz=7 )will also be shown in store quantity screen
       */
      log.info("Start checkProcurementCode_7 ...Call=> " + System.currentTimeMillis())
      /** ufm 711 removed RootApp.isProcureCode check here and introduced inside the method as we have call this method sure to fll proc code to show it in article Status info */
      if (hmSQArtEntities.size > 0 ) hmSQArtEntities = checkProcurementCode_7(params, hmSQArtEntities, RootApp.isProcureCode,con)
      log.info("End checkProcurementCode_7 ...  Call=> " + System.currentTimeMillis())
      /**removed the actor system calls to fetch the VK prices and directly fetching from table.(18.1.000)*/
      log.info("Start setting  VK prices  ...Call=> " + System.currentTimeMillis())
      if (hmSQArtEntities.size > 0 && !isFromRefresh) {setVKPrice(params, hmSQArtEntities)
        .onComplete {case _ => log.info("setting  VK prices completed ...Call=> " + System.currentTimeMillis())}
      }
      log.info("End setting  VK prices ...  Call=> " + System.currentTimeMillis())

      /*update moq and factor for the DC and article*/
      log.info("Start setMOQAndFactor ...Call=> " + System.currentTimeMillis())
      if (hmSQArtEntities.size > 0) setMOQAndFactor(hmSQArtEntities, con, params)
      log.info("End setMOQAndFactor ...  Call=> " + System.currentTimeMillis())
      log.info("Start getExistingSQArtEntities ...Call=> " + System.currentTimeMillis())
      if (hmSQArtEntities.size > 0) getExistingSQArtEntities(params, hmSQArtEntities, con)
      log.info("End getExistingSQArtEntities ...  Call=> " + System.currentTimeMillis())

      log.info("Start setReleaseStatus1 ...Call=> " + System.currentTimeMillis())
      /* set the first release status for store hierlfd , order day and first cutofftime  */
      if (hmSQArtEntities.size > 0) setReleaseStatus(params, hmSQArtEntities, ONE, con)
      log.info("End setReleaseStatus1 ...  Call=> " + System.currentTimeMillis())

      log.info("Start setReleaseStatus2 ...Call=> " + System.currentTimeMillis())
      /* set the second release status for store hierlfd , order day and first cutofftime  */
      if (hmSQArtEntities.size > 0) setReleaseStatus(params, hmSQArtEntities, TWO, con)
      log.info("End setReleaseStatus2 ...  Call=> " + System.currentTimeMillis())

      /* set promotion information at store level wherether it is  promotionable article or not */
      log.info("Start setPromotionInfo ...Call=> " + System.currentTimeMillis())
      if (hmSQArtEntities.size > 0) setPromotionInfo(params, hmSQArtEntities, isFromRefresh, con)
      log.info("End setPromotionInfo ...  Call=> " + System.currentTimeMillis())

      /*get promotion artcles based on FILTER*/
      log.info("Start getPromotionInfo ...Call=> " + System.currentTimeMillis())
      if (hmSQArtEntities.size > 0) hmSQArtEntities = getArtBsdOnPromotionSearch(params.promo, hmSQArtEntities)
      log.info("End getPromotionInfo ...  Call=> " + System.currentTimeMillis())
      
      /* set VA for the articles*/
      log.info("Start setVAInfo ...Call=> " + System.currentTimeMillis())
      if (hmSQArtEntities.size > 0) setVAInfo(params, hmSQArtEntities, con)
      log.info("End setVAInfo ...  Call=> " + System.currentTimeMillis())
      
      /*set expiry days */
       log.info("Start setExpiryDays ...Call=> " + System.currentTimeMillis())
       if (hmSQArtEntities.size > 0) setExpiryDays(params, hmSQArtEntities, con)
       log.info("End setExpiryDays ...  Call=> " + System.currentTimeMillis())
          
      isFromRefresh match {
        case false => {
          /*set the  buyingBdlQty */
          log.info("Start setBdlInfo ...Call=> " + System.currentTimeMillis())
          if (hmSQArtEntities.size > 0) setBdlInfo(hmSQArtEntities, con)
          log.info("End setBdlInfo ...  Call=> " + System.currentTimeMillis())

          /* calculate klbm =( dcmoq * buyingBdlQty)*/
          log.info("Start setCalculatedklbm ...Call=> " + System.currentTimeMillis())
          if (hmSQArtEntities.size > 0) setCalculatedklbm(params, hmSQArtEntities)
          log.info("End setCalculatedklbm ...  Call=> " + System.currentTimeMillis())

         /* 
		 	 *The communication to Akka Actors is done as mentioned below. The binding between non-Actor and Akka Actor is 
		 	 * done with future and the ask concept. The Timeout is the time that the future will wait for response.  
		 	 
          log.info("Start setting  VK prices actors ...Call=> " + System.currentTimeMillis())
          //to make the mutable hash map as immutable HashMap
          val input = new scala.collection.immutable.HashMap[ArtVarGeb, StoreQtyArticleEntity]()
          //		 	val output = new scala.collection.mutable.HashMap[ArtVarGeb,StoreQtyArticleEntity]()
          implicit val timeout = Timeout(2000.second)
          implicit val ec = RootApp.system.dispatcher

          var finalResult = new HashMap[ArtVarGeb, EKVKPrices]()
          val f = RootApp.priceGuard ? EKVKPriceInput(params, input ++ hmSQArtEntities, userId)
          f.onSuccess {
            case result: EKVKPriceResult => {
              val finalResult = result.hmSqa
              //The computed prices are updated to mutable HashMap
              hmSQArtEntities.foreach(sqe => {
                val result = finalResult.get(sqe._1).get
                sqe._2.ekBuyPriceToday_=(result.ekPrice)
                sqe._2.vkSellPrice_=(result.vkSellPrice)
                sqe._2.vkSellPriceDD1_=(result.vkSellPriceDD1)
                sqe._2.vkSellPriceDD2_=(result.vkSellPriceDD2)
              })

            }
          }
          log.info("End setting  VK prices  actors...  Call=> " + System.currentTimeMillis())*/

          /*set taxClass*/
          log.info("Start sethklTaxClassInfo ...Call=> " + System.currentTimeMillis())
          if (hmSQArtEntities.size > 0) sethklTaxClassInfo(params, hmSQArtEntities, con)
          log.info("End sethklTaxClassInfo ...  Call=> " + System.currentTimeMillis())
          /* set split information at store level and article level*/
          log.info("Start setIsSplitAllowedAndMaxSplitInfo ...Call=> " + System.currentTimeMillis())
          if (hmSQArtEntities.size > 0) setIsSplitAllowedAndMaxSplitInfo(params, hmSQArtEntities, con)
          log.info("End setIsSplitAllowedAndMaxSplitInfo ...  Call=> " + System.currentTimeMillis())

          /*set store  stock information*/
          log.info("Start setOpenStoreStock ...Call=> " + System.currentTimeMillis())
          if (hmSQArtEntities.size > 0) setOpenStoreStock(params, hmSQArtEntities, con)
          log.info("End setOpenStoreStock ...  Call=> " + System.currentTimeMillis())

        }
        case _ => doSetPriceFields(hmSQArtEntities, hmPrices)
      }

      /*As part of Enhance store quantity screen by UFO attributes,  the source of today and future order qty has changed 
				from green table to UFM transaction table by considering all order types.*/

      /* set total order qty to the article which are having delivery day today */
      log.info("Start setTodayDeldayOrdQty ...Call=> " + System.currentTimeMillis())
      if (!RootApp.isUFOAttributesReq && hmSQArtEntities.size > 0) setTodayDeldayOrdQty(params, hmSQArtEntities, con)
      log.info("End setTodayDeldayOrdQty ...  Call=> " + System.currentTimeMillis())

      /*set total order qty to the article which are having delivery day in future.*/
      log.info("Start setFutureDeldayOrdQty ...Call=> " + System.currentTimeMillis())

      if (!RootApp.isUFOAttributesReq && hmSQArtEntities.size > 0) setFutureDeldayOrdQty(params, hmSQArtEntities, con)
      log.info("End setFutureDeldayOrdQty ...  Call=> " + System.currentTimeMillis())

      log.info("Start ArticleAdditionalInfoUtil ...Call=> " + System.currentTimeMillis())
      /*1EGT151323 - ES MCC UFM Online article description*/
      ArticleAdditionalInfoUtil.setSQArtAddlInfo(hmSQArtEntities, params.ordDay, con)
      log.info("END ArticleAdditionalInfoUtil ...Call=> " + System.currentTimeMillis())

      log.info("Start setSGInfoData ...Call=> " + System.currentTimeMillis())
      /*As part of Enhance store quantity screen by UFO attributes 
			Sales data, promo info, Stock history, Adl order info will be fetched */
      if (RootApp.isUFOAttributesReq && hmSQArtEntities.size > 0) hmSQSGEntities = setSGInfoData(hmSQArtEntities, promoArtEntityList, params, getPuarArtikels(params.puar, articleMD), con, isFromRefresh)

      log.info("END setSGInfoData ...Call=> " + System.currentTimeMillis())

      if (hmSQArtEntities.size > 0 && params.commSupp != null && params.commSupp.size > 0) hmSQArtEntities = getArtBsdOnCommSuppSearch(UFMUtils.doSplit(params.commSupp), hmSQArtEntities)
     /**Fetching the article list based on the filter criteria 18.2.000*/
      log.info("Start getting blocked articles  ...Call=> " + System.currentTimeMillis())
      if (params.articleList!= null) hmSQArtEntities = getSqBlockdArt(params, hmSQArtEntities, con) 
      log.info("End getting blocked articles ...  Call=> " + System.currentTimeMillis())
   
     /*Set IBC Value for articles UFM-449*/
      log.info("Start setIBCArtValue ...Call=> " + System.currentTimeMillis())
      if (hmSQArtEntities.size > 0)  setIBCArtValue(params, hmSQArtEntities, con)
     
       if(params.blockArtList == "No")hmSQArtEntities = hmSQArtEntities.filterNot(ele => ele._2.getIBCArt && ele._2.getIBCtdy)
   /** UFM 713 - check whether open orders avliable or not for artciles whose have openorders from db(included in the list) but from movie no open orders*/          
    if(hmSQArtEntities.size > 0 && params.blockArtList!= null && params.blockArtList.equals("Yes"))
      if ((isMovieEnable)){
       hmSQArtEntities.filter(ele => ele._2.isFromNightRunNot).foreach(ele => {
         val openOrderFromMovie = ele._2.openOrdersList
         var _openOrderEntityList: ListBuffer[SQOpenOrderArticleEntity] = new ListBuffer()
         if(hmSQSGEntities.contains(ele._2.sortGrpNr)){
            val sgEntity = hmSQSGEntities.get(ele._2.sortGrpNr).get
            if (sgEntity.openOrdersList.contains(ele._2.avg)) _openOrderEntityList.++=(sgEntity.openOrdersList.get(ele._2.avg).get)
           }
         var todayOrders = _openOrderEntityList.filter(ele => dfMoive.format(ele.orderDate) == dfMoive.format(currentDate))
        if(todayOrders.isEmpty && openOrderFromMovie.isEmpty && ele._2.storeStock ==0) hmSQArtEntities.remove(ele._2.avg)
       /*UFM-740*/
       hmSQArtEntities.partition(ele=> ele._2.isFromNightRunNot)._2.foreach(fromNR=>{
            if(fromNR._2.artNr==ele._2.artNr && fromNR._2.varNr==ele._2.varNr && fromNR._2.storeStock==ele._2.storeStock && todayOrders.isEmpty && openOrderFromMovie.isEmpty && fromNR._2.skuBdl==ele._2.skuBdl )
            {
              hmSQArtEntities.remove(ele._2.avg)
            }
          })
        })
     }
      else
      {
        hmSQArtEntities.filter(ele => ele._2.isFromNightRunNot).foreach(ele => {
        var _openOrderEntityList: ListBuffer[SQOpenOrderArticleEntity] = new ListBuffer()
        if(hmSQSGEntities.contains(ele._2.sortGrpNr)){
            val sgEntity = hmSQSGEntities.get(ele._2.sortGrpNr).get
            if (sgEntity.openOrdersList.contains(ele._2.avg)) _openOrderEntityList.++=(sgEntity.openOrdersList.get(ele._2.avg).get)
           }         
        if( _openOrderEntityList.isEmpty && ele._2.storeStock ==0) hmSQArtEntities.remove(ele._2.avg)        
       /*UFM-740*/
        hmSQArtEntities.partition(ele=> ele._2.isFromNightRunNot)._2.foreach(fromNR=>{
            if(fromNR._2.artNr==ele._2.artNr && fromNR._2.varNr==ele._2.varNr && fromNR._2.storeStock==ele._2.storeStock &&  _openOrderEntityList.isEmpty && fromNR._2.skuBdl==ele._2.skuBdl)
            {
              hmSQArtEntities.remove(ele._2.avg)
            }
          })
      })
      }
     

      log.info("End setIBCArtValue ...  Call=> " + System.currentTimeMillis())

      log.info(" releaseStatus1:" + params.releaseStatus1 + " releaseStatus2:" + params.releaseStatus2)
       
      /* Commit the total transaction */
      con.commit()

      log.info(" USER [ " + params.loggedInUserID + " ]  STORE  [" + params.sid + "]  Number of  articles Loaded for the store order => " + hmSQArtEntities.size)

      log.info(" USER [ " + params.loggedInUserID + " ]  STORE  [" + params.sid + "]  End: getSQOrdEntities(): getSQOrdEntities method duration " + DateUtil.getLogDuration(startTime))

    } catch {
      case e: Exception => {
        log.error("getStkOrdEntities operation of Articles is failed:", e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try

    (hmSQArtEntities, hmSQSGEntities)
  } //end of getSQOrdEntities      

  def doSetPriceFields(hmSQInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], hmPrices: HashMap[ArtVarGeb, (Float, Boolean, Float, Float, Float, Float, String, String, String, Boolean, Int, Float, Float, Float)]) = {

    hmSQInf.foreach(ele => {
      hmPrices.contains(ele._1) match {
        case true => {

          ele._2.buyingBdlQty_=(hmPrices.get(ele._1).get._1)
          ele._2.isPromotionActive_=(hmPrices.get(ele._1).get._2)
          ele._2.klbm_=(hmPrices.get(ele._1).get._3)
          ele._2.vkSellPrice_=(hmPrices.get(ele._1).get._4)
          ele._2.vkSellPriceDD1_=(hmPrices.get(ele._1).get._5)
          ele._2.vkSellPriceDD2_=(hmPrices.get(ele._1).get._6)
          ele._2.taxClass_=(hmPrices.get(ele._1).get._7)
          ele._2.hklBez_=(hmPrices.get(ele._1).get._8)
          ele._2.va_=(hmPrices.get(ele._1).get._9)
          ele._2.isSplitAllowed_=(hmPrices.get(ele._1).get._10)
          ele._2.maxSplitAtArtLevel_=(hmPrices.get(ele._1).get._11)
          ele._2.storeOpenStock_=(hmPrices.get(ele._1).get._12)
          if(!isMovieEnable) ele._2.storeStock_=(hmPrices.get(ele._1).get._12)
          ele._2.openDelQtyCurrMonth_=(hmPrices.get(ele._1).get._13)
          ele._2.openDelQtyNextMonth_=(hmPrices.get(ele._1).get._14)
        }
        case _ => /*Nothing to do */
      }
    })
  } // end of doSetPriceFields

  /*
  * set the first release status for store hierlfd , order day and first cutoftime 
  */
  def setReleaseStatus(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], releaseNo: Int, con: Connection) = {
    var prst: PreparedStatement = null
    val proRelStatus = HashMap[Long, Int]()
    var isRelDone = true

    try {

      val artListByPro = hmSQrdInf.values.groupBy(_.projetId)
      val proIds = artListByPro.keySet.mkString(",")
      val releasedQuery = if (releaseNo == ONE) releasedQuery1(proIds) else releasedQuery2(proIds)

      log.debug(" releasedQuery:" + releasedQuery)

      /*check first release status for the store hierlfd and order day*/
      prst = con.prepareStatement(releasedQuery)

      prst.setString(1, FIN)
      prst.setString(2, RootAppConstants.STATUS_RUN)
      prst.setString(3, RootAppConstants.STATUS_WAIT)

      prst.setDate(4, DateUtil.toSqlDate(params.ordDay))
      prst.setInt(5, releaseNo)
      prst.setInt(6, params.storeHierLfd.toInt)
      prst.setInt(7, params.puar.toInt)

      val rs = prst.executeQuery()
      while (rs.next()) {
        var cnt = rs.getInt("cnt")

        proRelStatus.+=(rs.getLong("proId") -> rs.getInt("cnt"))

      }

      artListByPro.foreach(ele => {
        if (proRelStatus.contains(ele._1) && proRelStatus.get(ele._1).get > 0) {
          ele._2.map(ele => if (releaseNo == ONE) ele.isRelease1Done = true else ele.isRelease2Done = true)
        } else isRelDone = false
      })

      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("setReleaseStatus1() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setReleaseStatus1() failed:", e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
    } //end of finally
  } // end of setReleaseStatus1     

  /*
  * set release times for the given store
  */
  def setReleaseTime(params: StoreQtySelectedFilterEntity, cutOfTime: Int) = {
    var prst: PreparedStatement = null
    val timeZone = RootApp.timeZone
    val datFmt = DateUtil.dateTimewithSesFormat
    datFmt.setTimeZone(TimeZone.getTimeZone(timeZone))
    var con: Connection = null
    con = RootApp.datasource.getConnection()
    try {
      prst = con.prepareStatement(releasedTime.toString())
      prst.setString(1, FIN)
      prst.setString(2, RootAppConstants.STATUS_RUN)
      prst.setString(3, RootAppConstants.STATUS_WAIT)
      prst.setDate(4, DateUtil.toSqlDate(params.ordDay))
      prst.setInt(5, cutOfTime)
      prst.setInt(6, params.storeHierLfd.toInt)
      prst.setInt(7, params.puar.toInt)

      var rs = prst.executeQuery()
      while (rs.next()) {
        var dat = ""
        var timeStmp = rs.getTimestamp("lastTime")
        if (timeStmp != null)
          dat = datFmt.format(timeStmp)
        if (cutOfTime == ONE)
          params.releaseTime1_=(dat)
        else
          params.releaseTime2_=(dat)
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("setReleaseTime() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setReleaseTime() failed:", e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
      if (con != null) con.close()
    }
  }

  /*
  * set the second release status for store hierlfd , order day and first cutoftime 
  */
  /* def setReleaseStatus2(params:StoreQtySelectedFilterEntity,con: Connection)= {
		 	var prst:PreparedStatement      = null
	 try{
	   
		   	log.debug(" releasedQuery2:"+releasedQuery2.toString())
		   	
		   	/*check second release status for the store hierlfd and order day*/
		   	prst     = con.prepareStatement(releasedQuery2.toString())

      prst.setString(1, FIN)  						// par.status 
      prst.setString(2, RootAppConstants.STATUS_RUN) 
      prst.setString(3, RootAppConstants.STATUS_WAIT) 
      prst.setDate(4, DateUtil.getCurrentDate()) 	//trunc(par.bestell_dat) 
      prst.setInt(5, TWO)     						//par.best_ende_zeit
      
      prst.setInt(6, params.storeHierLfd.toInt)		//par.hier_lfd 
      prst.setInt(7, params.puar.toInt)				//par.eksg
      
	        val rs         = prst.executeQuery()
	        while (rs.next()) {	
	          var cnt       = rs.getInt("cnt")
	           if(cnt > 0) params.releaseStatus2_=(true) 
	         }
		   	if (rs != null) rs.close()
	    }catch {
	    	case sqlE:SQLException => { 
			log.error("setReleaseStatus1() failed:" ,sqlE)
			throw sqlE
	    	}
	    	case e:Exception => {
	 		log.error("setReleaseStatus1() failed:" ,e)
			throw e
	    	}
     	} finally {
     		if (prst != null) prst.close()
     	}//end of finally
  } // end of setReleaseStatus2     
  */
  /*
   * set the dc name 
  */
  def setDCInfo(params: StoreQtySelectedFilterEntity, hmSQInf: HashMap[ArtVarGeb, StoreQtyArticleEntity]) = {

    val dcMD = RootApp.proxyMD.getDCInfoMap()
    var dcName = ""
    if (params.dcNr != null && params.dcNr != "") {
      val dcArry: Array[String] = if (params.dcNr.contains(',')) params.dcNr.split(',')
      else Array("")
      if (params.dcNr.contains(',')) {
        for (x <- dcArry) {
          hmSQInf.foreach(ele => {
            /* This will return the dc name from dcMD */
            if (ele._2.dcNr == x.trim().toInt && dcMD.get(x.trim().toInt).get.dcName != null && !(dcMD.get(x.trim().toInt).get.dcName.equals(""))) {
              dcName = dcMD.get(x.trim().toInt).get.dcName
              ele._2.dcName_=(dcName)
            }

          })
        }
      } else {
        hmSQInf.foreach(ele => {
          /* This will return the dc name from dcMD */
          if (ele._2.dcNr == params.dcNr.trim().toInt && dcMD.get(params.dcNr.trim().toInt).get.dcName != null && !(dcMD.get(params.dcNr.trim().toInt).get.dcName.equals(""))) {
            dcName = dcMD.get(params.dcNr.trim().toInt).get.dcName
            ele._2.dcName_=(dcName)
          }
        })
      }

    }
    // set supplier name for the DSD articles
    setSuppName(hmSQInf)
  } //end of addArtDCList
  
  def setSuppName(hmSQInf: HashMap[ArtVarGeb, StoreQtyArticleEntity])={
    val con = RootApp.datasource.getConnection()
    val supNameMap = HashMap[Int, String]()    
    try {
     val  utilGlue = Some(new SAUtilGlue(con))
  hmSQInf.values.filter(_.flowType == "DSD").foreach(art=> {
    val supNameKey = supNameMap.get(art.dcNr)
          supNameKey match {
            case Some(x) => art.dcName_=(supNameKey.get)
            case _ => art.dcName_=(utilGlue.get.getSuppName(art.dcNr))
      }
    })
  }
    catch{
      case ex:Exception=> log.error("getLeadTimeInfo for a given filter criteria is failed:", ex)
    }
    finally{
      if(con != null) con.close
    }
  }


  /*
     * get the lead time information based on the rf artNr/varNr/gebNr and storeHierLfd Or SLHierLfd 
     */
  def getLeadTimeInfo(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {
    val pStmt = con.prepareStatement(leadTimeInfoQuery.toString())
    try {

      log.debug(" leadTimeInfoQuery.toString():" + leadTimeInfoQuery.toString())
      hmSQrdInf.foreach(eleArt => {
        var blnStoreFound = false

        pStmt.setInt(1, eleArt._2.artNr)
        pStmt.setInt(2, eleArt._2.varNr)
        pStmt.setInt(3, eleArt._2.gebiNr)
        pStmt.setInt(4, params.storeHierLfd.toInt) // store   hier lfd 
        pStmt.setDate(5, DateUtil.toSqlDate(params.ordDay))
        pStmt.setDate(6, DateUtil.toSqlDate(params.ordDay))

        val rs = pStmt.executeQuery()

        while (rs.next()) {

          blnStoreFound = true

          var lt1 = Option(rs.getInt("lt1"))
          if (rs.wasNull()) lt1 = None
          eleArt._2.LT1_=(lt1)

          var lt2 = Option(rs.getInt("lt2"))
          if (rs.wasNull()) lt2 = None
          eleArt._2.LT2_=(lt2)

          eleArt._2._bestelltag_Mo = if (rs.getInt("od1Mo") == 0) false else true
          eleArt._2._bestelltag_Di = if (rs.getInt("od1Di") == 0) false else true
          eleArt._2._bestelltag_Mi = if (rs.getInt("od1Mi") == 0) false else true
          eleArt._2._bestelltag_Do = if (rs.getInt("od1Do") == 0) false else true
          eleArt._2._bestelltag_Fr = if (rs.getInt("od1Fr") == 0) false else true
          eleArt._2._bestelltag_Sa = if (rs.getInt("od1Sa") == 0) false else true
          eleArt._2._bestelltag_So = if (rs.getInt("od1So") == 0) false else true

          eleArt._2._zweitelief_Mo = if (rs.getInt("od2Mo") == 0) false else true
          eleArt._2._zweitelief_Di = if (rs.getInt("od2Di") == 0) false else true
          eleArt._2._zweitelief_Mi = if (rs.getInt("od2Mi") == 0) false else true
          eleArt._2._zweitelief_Do = if (rs.getInt("od2Do") == 0) false else true
          eleArt._2._zweitelief_Fr = if (rs.getInt("od2Fr") == 0) false else true
          eleArt._2._zweitelief_Sa = if (rs.getInt("od2Sa") == 0) false else true
          eleArt._2._zweitelief_So = if (rs.getInt("od2So") == 0) false else true

          var lt1Mo = Option(rs.getInt("lt1Mo"))
          if (rs.wasNull()) lt1Mo = None
          eleArt._2._lieferzeit1_Mo = lt1Mo

          var lt1Di = Option(rs.getInt("lt1Di"))
          if (rs.wasNull()) lt1Di = None
          eleArt._2._lieferzeit1_Di = lt1Di

          var lt1Mi = Option(rs.getInt("lt1Mi"))
          if (rs.wasNull()) lt1Mi = None
          eleArt._2._lieferzeit1_Mi = lt1Mi

          var lt1Do = Option(rs.getInt("lt1Do"))
          if (rs.wasNull()) lt1Do = None
          eleArt._2._lieferzeit1_Do = lt1Do

          var lt1Fr = Option(rs.getInt("lt1Fr"))
          if (rs.wasNull()) lt1Fr = None
          eleArt._2._lieferzeit1_Fr = lt1Fr

          var lt1Sa = Option(rs.getInt("lt1Sa"))
          if (rs.wasNull()) lt1Sa = None
          eleArt._2._lieferzeit1_Sa = lt1Sa

          var lt1So = Option(rs.getInt("lt1So"))
          if (rs.wasNull()) lt1So = None
          eleArt._2._lieferzeit1_So = lt1So

          var lt2Mo = Option(rs.getInt("lt2Mo"))
          if (rs.wasNull()) lt2Mo = None
          eleArt._2._lieferzeit2_Mo = lt2Mo

          var lt2Di = Option(rs.getInt("lt2Di"))
          if (rs.wasNull()) lt2Di = None
          eleArt._2._lieferzeit2_Di = lt2Di

          var lt2Mi = Option(rs.getInt("lt2Mi"))
          if (rs.wasNull()) lt2Mi = None
          eleArt._2._lieferzeit2_Mi = lt2Mi

          var lt2Do = Option(rs.getInt("lt2Do"))
          if (rs.wasNull()) lt2Do = None
          eleArt._2._lieferzeit2_Do = lt2Do

          var lt2Fr = Option(rs.getInt("lt2Fr"))
          if (rs.wasNull()) lt2Fr = None
          eleArt._2._lieferzeit2_Fr = lt2Fr

          var lt2Sa = Option(rs.getInt("lt2Sa"))
          if (rs.wasNull()) lt2Sa = None
          eleArt._2._lieferzeit2_Sa = lt2Sa

          var lt2So = Option(rs.getInt("lt2So"))
          if (rs.wasNull()) lt2So = None
          eleArt._2._lieferzeit2_So = lt2So

        } //end of while

        if (rs != null) rs.close()

        /*If store not found then check for the SL hier LFD */
        if (!blnStoreFound) {

          pStmt.setInt(4, eleArt._2.slHierLfd) // sales line hier lfd 
          val rs = pStmt.executeQuery()

          while (rs.next()) {

            var lt1 = Option(rs.getInt("lt1"))
            if (rs.wasNull()) lt1 = None
            eleArt._2.LT1_=(lt1)

            var lt2 = Option(rs.getInt("lt2"))
            if (rs.wasNull()) lt2 = None
            eleArt._2.LT2_=(lt2)

            eleArt._2._bestelltag_Mo = if (rs.getInt("od1Mo") == 0) false else true
            eleArt._2._bestelltag_Di = if (rs.getInt("od1Di") == 0) false else true
            eleArt._2._bestelltag_Mi = if (rs.getInt("od1Mi") == 0) false else true
            eleArt._2._bestelltag_Do = if (rs.getInt("od1Do") == 0) false else true
            eleArt._2._bestelltag_Fr = if (rs.getInt("od1Fr") == 0) false else true
            eleArt._2._bestelltag_Sa = if (rs.getInt("od1Sa") == 0) false else true
            eleArt._2._bestelltag_So = if (rs.getInt("od1So") == 0) false else true

            eleArt._2._zweitelief_Mo = if (rs.getInt("od2Mo") == 0) false else true
            eleArt._2._zweitelief_Di = if (rs.getInt("od2Di") == 0) false else true
            eleArt._2._zweitelief_Mi = if (rs.getInt("od2Mi") == 0) false else true
            eleArt._2._zweitelief_Do = if (rs.getInt("od2Do") == 0) false else true
            eleArt._2._zweitelief_Fr = if (rs.getInt("od2Fr") == 0) false else true
            eleArt._2._zweitelief_Sa = if (rs.getInt("od2Sa") == 0) false else true
            eleArt._2._zweitelief_So = if (rs.getInt("od2So") == 0) false else true

            var lt1Mo = Option(rs.getInt("lt1Mo"))
            if (rs.wasNull()) lt1Mo = None
            eleArt._2._lieferzeit1_Mo = lt1Mo

            var lt1Di = Option(rs.getInt("lt1Di"))
            if (rs.wasNull()) lt1Di = None
            eleArt._2._lieferzeit1_Di = lt1Di

            var lt1Mi = Option(rs.getInt("lt1Mi"))
            if (rs.wasNull()) lt1Mi = None
            eleArt._2._lieferzeit1_Mi = lt1Mi

            var lt1Do = Option(rs.getInt("lt1Do"))
            if (rs.wasNull()) lt1Do = None
            eleArt._2._lieferzeit1_Do = lt1Do

            var lt1Fr = Option(rs.getInt("lt1Fr"))
            if (rs.wasNull()) lt1Fr = None
            eleArt._2._lieferzeit1_Fr = lt1Fr

            var lt1Sa = Option(rs.getInt("lt1Sa"))
            if (rs.wasNull()) lt1Sa = None
            eleArt._2._lieferzeit1_Sa = lt1Sa

            var lt1So = Option(rs.getInt("lt1So"))
            if (rs.wasNull()) lt1So = None
            eleArt._2._lieferzeit1_So = lt1So

            var lt2Mo = Option(rs.getInt("lt2Mo"))
            if (rs.wasNull()) lt2Mo = None
            eleArt._2._lieferzeit2_Mo = lt2Mo

            var lt2Di = Option(rs.getInt("lt2Di"))
            if (rs.wasNull()) lt2Di = None
            eleArt._2._lieferzeit2_Di = lt2Di

            var lt2Mi = Option(rs.getInt("lt2Mi"))
            if (rs.wasNull()) lt2Mi = None
            eleArt._2._lieferzeit2_Mi = lt2Mi

            var lt2Do = Option(rs.getInt("lt2Do"))
            if (rs.wasNull()) lt2Do = None
            eleArt._2._lieferzeit2_Do = lt2Do

            var lt2Fr = Option(rs.getInt("lt2Fr"))
            if (rs.wasNull()) lt2Fr = None
            eleArt._2._lieferzeit2_Fr = lt2Fr

            var lt2Sa = Option(rs.getInt("lt2Sa"))
            if (rs.wasNull()) lt2Sa = None
            eleArt._2._lieferzeit2_Sa = lt2Sa

            var lt2So = Option(rs.getInt("lt2So"))
            if (rs.wasNull()) lt2So = None
            eleArt._2._lieferzeit2_So = lt2So

          } //end of while
          if (rs != null) rs.close()
        } // end of if 
      }) // end of article loop
    } catch {
      case sqlE: SQLException => {
        log.error("getLeadTimeInfo for a given filter criteria is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getLeadTimeInfo for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } // end of getLeadTimeInfo  

  /*check  lead time definition exists for the  store hier lfd */
  def isLeadTimeExistForStoreHierLfd(artNr: Int, varNr: Int, gebiNr: Int, StoreHierLfd: String, con: Connection, pstmt: PreparedStatement): Boolean = {
    var blnIsExistgs = false
    var rs: ResultSet = null
    try {
      pstmt.setInt(1, artNr)
      pstmt.setInt(2, varNr)
      pstmt.setInt(3, gebiNr)
      pstmt.setInt(4, StoreHierLfd.toInt)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        val cnt = rs.getInt("cnt")
        blnIsExistgs = if (cnt == 0) false else true
      } //end of while

    } catch {
      case sqlE: SQLException => {
        log.error("isLeadTimeExistForStoreHierLfd for a given filter criteria is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("isLeadTimeExistForStoreHierLfd for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
    } //end of finally
    blnIsExistgs
  } // end of isStoreHierLfdExistInLeadTime   

  /*
	 * set  the having today as delivery day of  the article toal order qty
	 */
  def setTodayDeldayOrdQty(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {

    var prst: PreparedStatement = null
    var rs: ResultSet = null
    try {
      val todayDelDayTotalOrdQty = getTodayDelDayOrdQtyQuery(params) + groupByClass
      log.debug(" totalOrdQty:" + todayDelDayTotalOrdQty)
      prst = con.prepareStatement(todayDelDayTotalOrdQty.toString())
      prst.setString(1, FIN)
      prst.setString(2, params.storeHierLfd)
      prst.setDate(3, DateUtil.toSqlDate(params.ordDay))

      rs = prst.executeQuery()
      while (rs.next()) {
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val gebiNr = rs.getInt("gebiNr")
        val totalOrdQty = rs.getFloat("totalOrdQty")
        /* Prepare the article id, which will be used as unique key */
        var artID = new ArtVarGeb(artNr, varNr, gebiNr)

        if (hmSQrdInf.contains(artID)) {
          hmSQrdInf.get(artID).get.todayQty_=(totalOrdQty)
        }

      } // end of while loop

    } catch {
      case sqlE: SQLException => {
        log.error("setTodayDeldayOrdQty() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setTodayDeldayOrdQty() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()

    } //end of finally
  } // end of setTodayDeldayOrdQty  

    /*
	 * set  the having today as delivery day of  the article toal order qty
	 */
  def setFutureDeldayOrdQty(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    try {
      val futureDelDayTotalOrdQty = getFutureDelDayOrdQtyQuery(params) + groupByClass
      log.debug(" futureDelDayTotalOrdQty:" + futureDelDayTotalOrdQty)
      prst = con.prepareStatement(futureDelDayTotalOrdQty.toString())
      prst.setString(1, FIN)
      prst.setString(2, params.storeHierLfd)
      prst.setDate(3, DateUtil.toSqlDate(params.ordDay))

      rs = prst.executeQuery()
      while (rs.next()) {
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val gebiNr = rs.getInt("gebiNr")
        val totalOrdQty = rs.getFloat("totalOrdQty")

        /* Prepare the article id, which will be used as unique key */
        var artID = new ArtVarGeb(artNr, varNr, gebiNr)

        if (hmSQrdInf.contains(artID)) {
          hmSQrdInf.get(artID).get.futureQty_=(totalOrdQty)
        }

      } // end of while loop

    } catch {
      case sqlE: SQLException => {
        log.error("setFutureDeldayOrdQty() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setFutureDeldayOrdQty() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()

    } //end of finally
  } // end of setFutureDeldayOrdQty      

  /*
	 * set  the open stock information 
	 */
  def setOpenStoreStock(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    try {
      val STSTOCK = 1
      val CURRMONTH = 3
      val NEXTMONTH = 4

      val openStkQry = getOpenStockQtyQuery(params)
      log.debug(" getOpenStockQtyQuery:" + openStkQry)
      prst = con.prepareStatement(openStkQry.toString())

      prst.setString(1, WHOAMI) //name
      prst.setInt(2, ONE) // id
      prst.setInt(3, params.storeHierLfd.toInt) //hier_lfd
      prst.setDate(4, DateUtil.toSqlDate(params.ordDay)) //sysdate 
      prst.setInt(5, STSTOCK) //bestand_art_sl
      prst.setInt(6, CURRMONTH) //bestand_art_sl
      prst.setInt(7, NEXTMONTH) //bestand_art_sl
      prst.setInt(8, params.storeHierLfd.toInt) //hier_lfd

      rs = prst.executeQuery()
      while (rs.next()) {
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val ekGebiNr = rs.getInt("ekGebiNr")
        val vkGebiNr = rs.getInt("vkGebiNr")
        val bestandArtSl = rs.getInt("bestandArtSl")
        val openStock = rs.getFloat("openStock")

        /* Prepare the article id, which will be used as unique key */
        var artID = new ArtVarGeb(artNr, varNr, ekGebiNr)

        if (hmSQrdInf.contains(artID)) {
          if (hmSQrdInf.get(artID).get.salesBdl ==0) hmSQrdInf.get(artID).get.salesBdl=getVKGebiNr(artNr, varNr, ekGebiNr,con)
          //as part of ufm-843 we discovered that start of the day stock  data can be fetched from zb_markt_sales table.menge_stk code is replaced in the sales query 
          /*if (hmSQrdInf.get(artID).get.salesBdl == vkGebiNr && bestandArtSl == 1){
             hmSQrdInf.get(artID).get.storeOpenStock_=(openStock)
            //as part of ufm-628 we discovered that data can be fetched from zb_markt_sales table.menge_stk code is replaced in the sales query 
         //   if(!isMovieEnable) hmSQrdInf.get(artID).get.storeStock_=(openStock)
          }*/
          if (hmSQrdInf.get(artID).get.salesBdl == vkGebiNr && bestandArtSl == 3) hmSQrdInf.get(artID).get.openDelQtyCurrMonth_=(openStock)
          if (hmSQrdInf.get(artID).get.salesBdl == vkGebiNr && bestandArtSl == 4) hmSQrdInf.get(artID).get.openDelQtyNextMonth_=(openStock)
        }

      } // end of while loop

    } catch {
      case sqlE: SQLException => {
        log.error("setOpenStoreStock() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setOpenStoreStock() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()

    } //end of finally
  } // end of setOpenStoreStock     
 
  
  
  def getVKGebiNr(artNr:Int, varNr:Int, gebiNr:Int,con:Connection)={
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var vkGebiNr= gebiNr
    try{
    
      pStmt = con.prepareStatement("select zb300k01.getVkGebiNr(?,?,?,trunc(sysdate)) vkgebinr from dual")
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, varNr)
      pStmt.setInt(3, gebiNr)
     
      rs = pStmt.executeQuery()
      if (rs.next()) vkGebiNr =rs.getInt("vkgebinr")
      
    }
    catch {
      case sqlE: SQLException => {
        log.error("getVKGebiNr() has failed")
        
      }
      case e: Exception => {
        log.error("getVKGebiNr() has failed")
       
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    vkGebiNr
  }
  /*
 	 * set open stock  information for current and next month
 	 */
  def setCurrAndNextMonthStoreStock(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {
    var stmt: CallableStatement = null
    try {

      stmt = con.prepareCall("{  call nw610k01.nw610p01_lief_rueck(?, ?, ?, ?,?,?,?,?,?,?)}")
      log.debug(" setCurrAndNextMonthStoreStock: procedure  {  call nw610k01.nw610p01_lief_rueck(?, ?, ?, ?,?,?,?,?,?,?)} ")
      hmSQrdInf.foreach(artEle => {

        /* set the input values */
        stmt.setInt(1, artEle._2.artNr)
        stmt.setInt(2, artEle._2.varNr)
        stmt.setInt(3, artEle._2.salesBdl)
        stmt.setInt(4, params.storeHierLfd.toInt)

        stmt.registerOutParameter(5, java.sql.Types.FLOAT)
        stmt.registerOutParameter(6, java.sql.Types.FLOAT)
        stmt.registerOutParameter(7, java.sql.Types.FLOAT)
        stmt.registerOutParameter(8, java.sql.Types.FLOAT)
        stmt.registerOutParameter(9, java.sql.Types.FLOAT)
        stmt.registerOutParameter(10, java.sql.Types.VARCHAR)

        /* Execute the procedure call */
        stmt.execute();

        val objCurr = stmt.getObject(5)
        if (objCurr != null) artEle._2.openDelQtyCurrMonth_=((objCurr.asInstanceOf[Double]).toFloat)

        val objNext = stmt.getObject(7)
        if (objNext != null) artEle._2.openDelQtyNextMonth_=((objNext.asInstanceOf[Double]).toFloat)

      }) // end of loop 
    } catch {
      case sqlE: SQLException => {
        log.error("setCurrAndNextMonthStoreStock() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setCurrAndNextMonthStoreStock() failed:", e)
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()

    } //end of finally
  } // end of setCurrAndNextMonthStoreStock    

  def getTodayDelDayOrdQtyQuery(params: StoreQtySelectedFilterEntity): String = {
    var result = ""
    result = totalOrdQtyQuery.toString() + todayDelDayOrdQty.toString()
    result
  } // end of getTodayDelDayOrdQtyQuery

  def getFutureDelDayOrdQtyQuery(params: StoreQtySelectedFilterEntity): String = {
    var result = ""
    result = totalOrdQtyQuery.toString() + futureDelDayOrdQty.toString()
    result
  } // end of getFutureDelDayOrdQtyQuery  

  def getOpenStockQtyQuery(params: StoreQtySelectedFilterEntity): String = {
    var result = ""
    result = openStockQuery.toString() + params.getWhereClauseForOpenStock()
    result
  } // end of getFutureDelDayOrdQtyQuery     

  /*
	 * Update MOQ and FACTOR for the DC and article
	 */
  def setMOQAndFactor(hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection, params: StoreQtySelectedFilterEntity) = {
    val pStmt = con.prepareStatement(hierLfdAndSaleLineNrQry.toString())
    try {

      log.debug(" hierLfdAndSaleLineNrQry.toString():" + hierLfdAndSaleLineNrQry.toString())
      /*
			  * Get the hier lfd and salesLineNr  from rt_vl2 and  zb_vl which is active
			  */
      val lisalesHierLfd = getHierLfdAndSaleLineNr(con, pStmt, params)
      var lfd = 0; var salesLineNr = 0;
      if (lisalesHierLfd.size >= 2) { lfd = lisalesHierLfd(0); salesLineNr = lisalesHierLfd(1) }
      hmSQrdInf.foreach(eleArt => {
        /*
		       * Getting  moq and factor for  the DC and article 
 	    	   */
        //  log.debug(" setMOQAndFactor: lfd:"+lfd)
        // log.debug(" setMOQAndFactor: salesLineNr:"+salesLineNr)
        val liMoqOrdFact = getMOQAndFactor(eleArt._2.artNr, eleArt._2.varNr, eleArt._2.gebiNr, eleArt._2.dcNr, lfd, con)
        var moq = 1f; var orderFactor = false;
        if (liMoqOrdFact.size >= 2) { moq = liMoqOrdFact(0); orderFactor = (if (liMoqOrdFact(1) == 0f) false else true) }

        eleArt._2.dcmoq_=(moq)
        eleArt._2.dcFactor_=(orderFactor)
        eleArt._2.slHierLfd_=(lfd)
        eleArt._2.salesLineNr_=(salesLineNr)

      }) // end of article
    } catch {
      case sqlE: SQLException => {
        log.error("updMOQAndFactor for a given filter criteria is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("updMOQAndFactor for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } // end of updMOQAndFactor   

  /**
   * IM20665491:Hierarchy exception concept
   */
  def checkProcurementCode_7(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], isProcureCode:String,con: Connection): scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var resHmSQArtEntities = new scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity]
    var pstmt: PreparedStatement = null
    val stHierLfd = params.storeHierLfd.toInt
    val vlHierLfd = RootApp.vl_HierLfd
    var blnProcCode_7_st: Boolean = false
    var blnRec_st_found: Boolean = false

    var blnProcCode_7_vl: Boolean = false
    var blnRec_vl_found: Boolean = false

    var blnProcCode_7_gr: Boolean = false
    var blnRec_gr_found: Boolean = false
    var isProcCode7 = false

    var rs: ResultSet = null
    try {

      log.debug(" qry4ProcurementCode_7.toString():" + qry4ProcurementCode_7.toString())
      pstmt = con.prepareStatement(qry4ProcurementCode_7.toString())
      hmSQrdInf.foreach(eleArt => {
        pstmt.setDate(1, DateUtil.toSqlDate(params.ordDay))
        pstmt.setInt(2, eleArt._2.artNr)
        pstmt.setInt(3, eleArt._2.varNr)
        pstmt.setInt(4, eleArt._2.gebiNr)
        pstmt.setInt(5, eleArt._2.dcNr)

        /*in case of store exception*/
        pstmt.setInt(6, stHierLfd)
        rs = pstmt.executeQuery()
        while (rs.next()) {
          val beschaf_kz = rs.getInt("beschaf_kz")
          eleArt._2.setprocCode_=(beschaf_kz)          
          blnRec_st_found = true
          if (beschaf_kz != 7) blnProcCode_7_st = true
        } //end of while	      
        if(blnRec_st_found && isProcureCode.equalsIgnoreCase("N"))
        {
          resHmSQArtEntities += (eleArt._1 -> eleArt._2)
        }
        else if (blnProcCode_7_st) {
          resHmSQArtEntities += (eleArt._1 -> eleArt._2)
        } else if (blnRec_st_found && !blnProcCode_7_st) {
          //nothing to do : article is not show for ordering 
          isProcCode7= true
        } else {
          /*in case of sales line  exception*/
          pstmt.setInt(6, vlHierLfd)
          rs = pstmt.executeQuery()
          while (rs.next()) {
            val beschaf_kz = rs.getInt("beschaf_kz")
            eleArt._2.setprocCode_=(beschaf_kz)
            blnRec_vl_found = true
            if (beschaf_kz != 7) blnProcCode_7_vl = true
          } //end of while	      
          if(blnRec_vl_found && isProcureCode.equalsIgnoreCase("N"))
          {
          resHmSQArtEntities += (eleArt._1 -> eleArt._2)
          }
          else if (blnProcCode_7_vl) {
            resHmSQArtEntities += (eleArt._1 -> eleArt._2)
          }else if (blnRec_vl_found && !blnProcCode_7_vl) {
            //nothing to do : article is not show for ordering 
            isProcCode7 = true 
          } else {

            /*in case of group level  exception*/
            pstmt.setInt(6, 0)
            rs = pstmt.executeQuery()
            while (rs.next()) {
              val beschaf_kz = rs.getInt("beschaf_kz")
              eleArt._2.setprocCode_=(beschaf_kz)
              blnRec_gr_found = true
              if (beschaf_kz != 7) blnProcCode_7_gr = true
            } //end of while        
          if(blnRec_gr_found && isProcureCode.equalsIgnoreCase("N"))
          {
          resHmSQArtEntities += (eleArt._1 -> eleArt._2)
          }
          else if (blnProcCode_7_gr) {
              resHmSQArtEntities += (eleArt._1 -> eleArt._2)
            } else if (blnRec_gr_found && !blnProcCode_7_gr) {
              //nothing to do : article is not show for ordering 
              isProcCode7 =true
            } else {
              /*article not at all defined for procurement code in the table then  show that record for ordering*/
              resHmSQArtEntities += (eleArt._1 -> eleArt._2)
            } // end of  group check 

          } // end of  sales check 
        } // end of  store check   
      if(!resHmSQArtEntities.contains(eleArt._1)) {  
        if(isProcCode7 && params.blockArtList!= null && params.blockArtList.equals("Yes") && isProcureCode.equalsIgnoreCase("J")){
           isMovieEnable match {
        case true =>{            
             val stoc = eleArt._2.storeStock 
             val openOrders = eleArt._2.openOrdersList
             val currentOpenOrdersExists = checkOpenOrdersForProc7artForMovie(params,eleArt._2,con) //done dc check
             if(stoc>=0 || openOrders.size>0 || currentOpenOrdersExists) { 
             //  eleArt._2.delDay1_=(_);eleArt._2.delDay2_=(_)
               eleArt._2.isFromNightRunNot_=(true);resHmSQArtEntities += (eleArt._1 -> eleArt._2)
               }
              
            }
        case false  =>{
             val openOrdsExists =checkOpenOrdersForProc7art(params,eleArt._2,con)  //done dc check
             val stockExists = checkStocForProc7art(params,eleArt._2,con)  
             if(openOrdsExists || stockExists)
               {
            //   eleArt._2.delDay1_=(_);eleArt._2.delDay2_=(_)
               eleArt._2.isFromNightRunNot_=(true);resHmSQArtEntities += (eleArt._1 -> eleArt._2)
               
               }
             }
        }
        }
        } 
        blnProcCode_7_st = false
        blnRec_st_found = false

        blnProcCode_7_vl = false
        blnRec_vl_found = false

        blnProcCode_7_gr = false
        blnRec_gr_found = false
        isProcCode7 =false

      }) // end of article

    } catch {
      case sqlE: SQLException => {
        log.error("  checkProcurementCode_7() for a given filter criteria is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" checkProcurementCode_7() for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of finally
    resHmSQArtEntities
  } // end of checkProcurementCode_7     

  /**
   * To get the moq and  factor   for that DC and article
   */
  def getMOQAndFactor(artNo: Int, varNo: Int, bundleNo: Int, dcNo: Int, storeHielLfd: Int, con: Connection): ListBuffer[Float] = {
    var liResult = new ListBuffer[Float]()
    var stmt: CallableStatement = null
    try {
      stmt = con.prepareCall("{call zb020k01.GET_MIAB_MENGE_VIELFACH(?,?,?,?,?,?,?,?)}")

      /* set the input values */
      stmt.setInt(1, artNo)
      stmt.setInt(2, varNo)
      stmt.setInt(3, bundleNo)
      stmt.setInt(4, storeHielLfd)
      stmt.setInt(5, dcNo)
      stmt.setDate(6, new java.sql.Date(new java.util.Date().getTime()));

      /* Register the output values */
      stmt.registerOutParameter(7, java.sql.Types.INTEGER)
      stmt.registerOutParameter(8, java.sql.Types.INTEGER)

      /* Execute the procedure call */
      stmt.execute();

      /* Fetch the result from the out parameters */
      var moq = stmt.getFloat(7)
      var factor = stmt.getFloat(8)

      liResult.append(moq)
      liResult.append(factor)

    } catch {
      case e: Exception =>
        log.error(" getMOQAndFactor:", e)
        throw e
    } finally {
      if (stmt != null) stmt.close()
    }

    liResult
  } //end of getMOQAndFactor

  /*
	 * set  the delivery days 
	 */
  def setDelDays(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {
    var stmt: CallableStatement = null
    try {

      stmt = con.prepareCall("{  ? = call zb020k01.get_lief_dat(?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,? )  }")
      setDelDay1(params, hmSQrdInf, con, stmt)
      setDelDay2(params, hmSQrdInf, con, stmt)
    } catch {
      case sqlE: SQLException => {
        log.error("setDelDays for a given filter criteria is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setDelDays for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
  } // end of setDelDays 	

  /*
	 * set  the setDelDay1
	 */
  def setDelDay1(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection, stmt: CallableStatement) = {
    try {
      hmSQrdInf.foreach(eleArt => {
        /* Register the output values */
        stmt.registerOutParameter(1, java.sql.Types.DATE)
        /* set the input values */
        stmt.setDate(2, DateUtil.toSqlDate(params.ordDay))

        if (eleArt._2.LT1 == None) stmt.setObject(3, null) else stmt.setInt(3, eleArt._2.LT1.get)

        if (eleArt._2.bestelltag_Mo) stmt.setInt(4, 1) else stmt.setInt(4, 0)
        if (eleArt._2.lieferzeit1_Mo == None) stmt.setObject(5, null) else stmt.setInt(5, eleArt._2.lieferzeit1_Mo.get)

        if (eleArt._2.bestelltag_Di) stmt.setInt(6, 1) else stmt.setInt(6, 0)
        if (eleArt._2.lieferzeit1_Di == None) stmt.setObject(7, null) else stmt.setInt(7, eleArt._2.lieferzeit1_Di.get)

        if (eleArt._2.bestelltag_Mi) stmt.setInt(8, 1) else stmt.setInt(8, 0)
        if (eleArt._2.lieferzeit1_Mi == None) stmt.setObject(9, null) else stmt.setInt(9, eleArt._2.lieferzeit1_Mi.get)

        if (eleArt._2.bestelltag_Do) stmt.setInt(10, 1) else stmt.setInt(10, 0)
        if (eleArt._2.lieferzeit1_Do == None) stmt.setObject(11, null) else stmt.setInt(11, eleArt._2.lieferzeit1_Do.get)

        if (eleArt._2.bestelltag_Fr) stmt.setInt(12, 1) else stmt.setInt(12, 0)
        if (eleArt._2.lieferzeit1_Fr == None) stmt.setObject(13, null) else stmt.setInt(13, eleArt._2.lieferzeit1_Fr.get)

        if (eleArt._2.bestelltag_Sa) stmt.setInt(14, 1) else stmt.setInt(14, 0)
        if (eleArt._2.lieferzeit1_Sa == None) stmt.setObject(15, null) else stmt.setInt(15, eleArt._2.lieferzeit1_Sa.get)

        if (eleArt._2.bestelltag_So) stmt.setInt(16, 1) else stmt.setInt(16, 0)
        if (eleArt._2.lieferzeit1_So == None) stmt.setObject(17, null) else stmt.setInt(17, eleArt._2.lieferzeit1_So.get)

        stmt.setInt(18, params.storeHierLfd.toInt)
        stmt.setNull(19, java.sql.Types.DATE)
        stmt.setDate(20, DateUtil.toSqlDate(params.ordDay))
        /* Execute the procedure call */
        stmt.execute();

        /* Fetch the result from the out parameters */
        var delDay1 = stmt.getDate(1)
        //log.debug("setDelDay1: delDay1:"+delDay1)
        if (delDay1 != null) eleArt._2.delDay1_=(DateUtil.toUtilDate(delDay1))

      }) // end of article
    } catch {
      case sqlE: SQLException => {
        log.error("setDelDay1() for a given filter criteria is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setDelDay1() for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
    } //end of finally
  } // end of setDelDay1 	

  /*
	 * set  the setDelDay2
	 */
  def setDelDay2(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection, stmt: CallableStatement) = {
    try {
      hmSQrdInf.foreach(eleArt => {
        /* Register the output values */
        stmt.registerOutParameter(1, java.sql.Types.DATE)
        /* set the input values */
        stmt.setDate(2, DateUtil.toSqlDate(params.ordDay))

        if (eleArt._2.LT2 == None) stmt.setObject(3, null) else stmt.setInt(3, eleArt._2.LT2.get)

        if (eleArt._2.zweitelief_Mo) stmt.setInt(4, 1) else stmt.setInt(4, 0)
        if (eleArt._2.lieferzeit2_Mo == None) stmt.setObject(5, null) else stmt.setInt(5, eleArt._2.lieferzeit2_Mo.get)

        if (eleArt._2.zweitelief_Di) stmt.setInt(6, 1) else stmt.setInt(6, 0)
        if (eleArt._2.lieferzeit2_Di == None) stmt.setObject(7, null) else stmt.setInt(7, eleArt._2.lieferzeit2_Di.get)

        if (eleArt._2.zweitelief_Mi) stmt.setInt(8, 1) else stmt.setInt(8, 0)
        if (eleArt._2.lieferzeit2_Mi == None) stmt.setObject(9, null) else stmt.setInt(9, eleArt._2.lieferzeit2_Mi.get)

        if (eleArt._2.zweitelief_Do) stmt.setInt(10, 1) else stmt.setInt(10, 0)
        if (eleArt._2.lieferzeit2_Do == None) stmt.setObject(11, null) else stmt.setInt(11, eleArt._2.lieferzeit2_Do.get)

        if (eleArt._2.zweitelief_Fr) stmt.setInt(12, 1) else stmt.setInt(12, 0)
        if (eleArt._2.lieferzeit2_Fr == None) stmt.setObject(13, null) else stmt.setInt(13, eleArt._2.lieferzeit2_Fr.get)

        if (eleArt._2.zweitelief_Sa) stmt.setInt(14, 1) else stmt.setInt(14, 0)
        if (eleArt._2.lieferzeit2_Sa == None) stmt.setObject(15, null) else stmt.setInt(15, eleArt._2.lieferzeit2_Sa.get)

        if (eleArt._2.zweitelief_So) stmt.setInt(16, 1) else stmt.setInt(16, 0)
        if (eleArt._2.lieferzeit2_So == None) stmt.setObject(17, null) else stmt.setInt(17, eleArt._2.lieferzeit2_So.get)

        stmt.setInt(18, params.storeHierLfd.toInt)
        if (eleArt._2.delDay1 != null) stmt.setDate(19, DateUtil.toSqlDate(eleArt._2.delDay1))
        else stmt.setNull(19, java.sql.Types.DATE)
        stmt.setDate(20, DateUtil.toSqlDate(params.ordDay))
        /* Execute the procedure call */
        stmt.execute();

        /* Fetch the result from the out parameters */
        var delDay2 = stmt.getDate(1)
        //log.debug("setDelDay2: delDay2:"+delDay2)
        if (delDay2 != null) eleArt._2.delDay2_=(DateUtil.toUtilDate(delDay2))

      }) // end of article
    } catch {
      case sqlE: SQLException => {
        log.error("setDelDay2() for a given filter criteria is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setDelDay2() for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
    } //end of finally
  } // end of setDelDay2 	    

  /*
	 * set the  buyingBdlQty ,salesBdl and buyingBdl
	 */
  def setBdlInfo(hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {

    val pStmt = con.prepareStatement(artBdlInfoQry.toString())
    try {
      log.debug(" artBdlInfoQry.toString():" + artBdlInfoQry.toString())

      hmSQrdInf.foreach(eleArt => {
        val bundleQty = getBdlInfo(eleArt._2.artNr, eleArt._2.gebiNr, con, pStmt)
        eleArt._2.buyingBdlQty_=(bundleQty)
      }) // end of article
    } catch {
      case sqlE: SQLException => {
        log.error("setBdlInfo() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setBdlInfo() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } // end of setBdlInfo   

  /**
   * To get buyingBdlQty ,salesBdl and buyingBdl
   */
  def getBdlInfo(artNr: Int, gebiNr: Int, con: Connection, pStmt: PreparedStatement): Float = {
    var rs: java.sql.ResultSet = null
    var buyingBdlQty = 0f
    try {
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, gebiNr)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        buyingBdlQty = rs.getFloat("buyingBdlQty")

      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getBdlInfo() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    buyingBdlQty
  } //end of getBdlInfo		

  /*
	 * set setCalculatedklbm  tat is dcmoq * buyingBdlQty
	 */
  def setCalculatedklbm(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity]) = {

    try {

      hmSQrdInf.foreach(eleArt => {
        eleArt._2.klbm_=(eleArt._2.dcmoq * eleArt._2.buyingBdlQty) // set the buying price
      }) // end of article
    } catch {
      case e: Exception => {
        log.error("setCalculatedklbm() failed:", e)
        throw e
      }
    } finally {

    } //end of finally
  } // end of setCalculatedklbm 	

  /**
   * To get   all the promotion which are available for the given article
   */
  /* def getPromoEntities(sqae: StoreQtyArticleEntity, vlHierLfd: Int ,stHierLfd:Int): ListBuffer[ArticlePromotionEntity] = {

    var con: Connection = null

    var liResult = new ListBuffer[ArticlePromotionEntity]()
    var rs: java.sql.ResultSet = null
    var pStmtSaleInfo: PreparedStatement = null
    var pStmtPromoYr: PreparedStatement = null
    try {
      Get DB connection
      con = RootApp.datasource.getConnection()
      pStmtPromoYr = con.prepareStatement(qry4PromoYear.toString())
      pStmtSaleInfo = con.prepareStatement(qry4SaleInfo.toString())


      log.debug(" qry4PromoYear:" + qry4PromoYear.toString())
      log.debug(" qry4SaleInfo:" + qry4SaleInfo.toString())


      liResult = UFMUtils.getArtListPromoInfo(DateUtil.today, sqae.avg, false, con)

      	get the sales(abgang) information  
      liResult.foreach(ele => {
        val promoYr = getPromoYear(ele.promotionId, con, pStmtPromoYr)
        val salsInfo = getPromoSalesInfo(ele.promotionId, promoYr, stHierLfd, sqae, con, pStmtSaleInfo)
        ele.abgang_=(salsInfo)

      })

    } catch {
      case e: Exception =>
        log.error(" getPromoEntities() falied " ,e)
        throw e
    } finally {
      if (rs != null) rs.close()
      if (pStmtPromoYr != null) pStmtPromoYr.close()
      if (pStmtSaleInfo != null) pStmtSaleInfo.close()
      if (con != null) con.close()
    }
    liResult
  } //end of getPromoEntities	    

   /*get the sales(abgang) information  for promotiion*/
  private def getPromoSalesInfo(promoId: Long,promoYr:Int,stHiefLfd: Int, sqae: StoreQtyArticleEntity,  con: Connection, pStmt: PreparedStatement): Float = {
    var salesInfo = 0f
    var rs: java.sql.ResultSet = null
    var isExistPromoYr = false
    try {
      pStmt.setLong(1, promoYr)
      pStmt.setInt(2, sqae.artNr)
      pStmt.setInt(3, sqae.varNr)
      pStmt.setInt(4, sqae.salesBdl)
      pStmt.setLong(5, promoId)
      pStmt.setInt(6, stHiefLfd)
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

  
  /*get promotion year information  for promotiion*/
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
        case _ =>  /**/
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

  
  /*get default promotion year information  for promotiion*/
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
  * */

  /*
	 * set  Margin  Info
	 */
  def setMarginInfo(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {

    val pStmt = con.prepareStatement(marginQry.toString())
    //val pStmtCnt = con.prepareStatement(marginCntQry.toString())
    try {

      log.debug(" marginQry:" + marginQry.toString())
      //log.debug(" marginCntQry:"+marginCntQry.toString())

      hmSQrdInf.foreach(eleArt => {
        var blnStoreFound = false
        pStmt.setDate(1, DateUtil.toSqlDate(params.ordDay))
        pStmt.setInt(2, eleArt._2.artNr)
        pStmt.setInt(3, eleArt._2.varNr)
        pStmt.setInt(4, eleArt._2.gebiNr)
        pStmt.setInt(5, eleArt._2.salesBdl)
        pStmt.setInt(6, eleArt._2.dcNr)
        pStmt.setInt(7, params.storeHierLfd.toInt) // store   hier lfd 

        val rsFound = pStmt.executeQuery()

        while (rsFound.next()) {
          val margin = rsFound.getFloat("margin")
          eleArt._2.margin_=(margin)
          blnStoreFound = true
        } // end of while 

        /*close the RS */
        if (rsFound != null) rsFound.close()

        /*If store not found then check for the SL hier LFD */
        if (!blnStoreFound) {
          pStmt.setInt(6, eleArt._2.slHierLfd) // sales line hier lfd 
          val rs = pStmt.executeQuery()
          while (rs.next()) {
            val margin = rs.getFloat("margin")
            eleArt._2.margin_=(margin)
          } // end of while loop
          if (rs != null) rs.close()

        } // end of if 

      }) // end of article

    } catch {
      case sqlE: SQLException => {
        log.error("setMarginInfo() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setMarginInfo() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } // end of setMarginInfo 

  /*
	 * set  the open stock information 
	 */
  def setMarginInfoOld(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {
    var prst: PreparedStatement = null
    try {

      log.debug(" setMarginInfo=> marginQryOld:" + marginQryOld)
      prst = con.prepareStatement(marginQryOld.toString())
      prst.setDate(1, DateUtil.toSqlDate(params.ordDay))
      val rs = prst.executeQuery()
      while (rs.next()) {
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val ekGebiNr = rs.getInt("gebiNr")
        val dcNr = rs.getInt("dcNr")
        val HierLfd = rs.getInt("HierLfd")
        val margin = rs.getFloat("margin")

        /* Prepare the article id, which will be used as unique key */
        var artID = new ArtVarGeb(artNr, varNr, ekGebiNr)

        if (hmSQrdInf.contains(artID)) {
          /* check for store hierlfd */
          if (hmSQrdInf.get(artID).get.dcNr == dcNr && params.storeHierLfd.toInt == HierLfd) hmSQrdInf.get(artID).get.margin_=(margin)
          /* check for SL hierlfd */
          else if (hmSQrdInf.get(artID).get.dcNr == dcNr && hmSQrdInf.get(artID).get.slHierLfd == HierLfd) hmSQrdInf.get(artID).get.margin_=(margin)
        }

      } // end of while loop
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("setMarginInfo() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setMarginInfo() failed:", e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()

    } //end of finally
  } // end of setMarginInfo    

  /*
	 * set  va  Info
	 */
  def setVAInfo(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {

    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(vaQry.toString())
      log.debug(" vaQry.toString():" + vaQry.toString())

      hmSQrdInf.foreach(eleArt => {
        val va = getVA(eleArt._2.artNr, eleArt._2.gebiNr, con, pStmt, params)
        eleArt._2.va_=(va) // set the VA
      }) // end of article

    } catch {
      case sqlE: SQLException => {
        log.error("setVAInfo() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setVAInfo() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } // end of setVAInfo 

  /**
   * To get    Margin And ekBuyPrice Info
   */
  def getVA(artNr: Int, gebiNr: Int, con: Connection, pStmt: PreparedStatement, params: StoreQtySelectedFilterEntity): String = {
    var va = ""
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setDate(1, DateUtil.toSqlDate(params.ordDay))
      pStmt.setInt(2, artNr)
      pStmt.setInt(3, gebiNr)

      rs = pStmt.executeQuery()
      while (rs.next()) {
        va = rs.getString("va")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getVA() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    va
  } //end of getVA	

   /*To set expiry days each article*/
  def setExpiryDays(params: StoreQtySelectedFilterEntity,
                     hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(qryForExpiryDates)
      log.debug(" qryForExpiryDates :" + qryForExpiryDates)
      hmSQrdInf.foreach(eleArt => {
        val expiryDates = getExpiryDays(eleArt._2.artNr, eleArt._2.varNr, con, pStmt, params)
        eleArt._2.setExpiryDays_=(expiryDates)
      })
    } catch {
      case sqlE: SQLException => {
        log.error("setExpiryDates() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setExpiryDates() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    }
  }
  
  /*To get expiry days each article*/
  def getExpiryDays(artNr: Int, varNr: Int, con: Connection,
                    pStmt: PreparedStatement, params: StoreQtySelectedFilterEntity): String = {
    var expiryDates = ""
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setDate(1, DateUtil.toSqlDate(params.ordDay))
      pStmt.setInt(2, artNr)
      pStmt.setInt(3, varNr)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val expDays = rs.getString("expirydates")
        if (expDays != null) expiryDates = expDays
      }
    } catch {
      case e: Exception =>
        log.error(" getExpiryDates() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()
    }
    expiryDates
  }// end of getExpiryDates
  
 
  /*
	 * set  tax information
	 */
  def sethklTaxClassInfo(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {

    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(taxClassQry.toString())
      log.debug(" taxClassQry.toString():" + taxClassQry.toString())
      hmSQrdInf.foreach(eleArt => {
        val liBdl = gethklTaxClassInfo(eleArt._2.artNr, con, pStmt, params)
        if (liBdl.size >= 2) {
          eleArt._2.taxClass_=(liBdl(0)) // set the margin
          eleArt._2.hklBez_=(liBdl(1)) // set the buying price

        }
      }) // end of article
    } catch {
      case sqlE: SQLException => {
        log.error(" sethklTaxClassInfo() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" sethklTaxClassInfo() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } // end of sethklTaxClassInfo 

  /**
   * To get    sell price Info
   */
  def gethklTaxClassInfo(artNr: Int, con: Connection, pStmt: PreparedStatement, params: StoreQtySelectedFilterEntity): ListBuffer[String] = {
    var liResult = new ListBuffer[String]()
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setDate(1, DateUtil.toSqlDate(params.ordDay))
      pStmt.setDate(2, DateUtil.toSqlDate(params.ordDay))
      pStmt.setInt(3, artNr)

      rs = pStmt.executeQuery()
      while (rs.next()) {
        val taxClass = rs.getString("taxClass")
        val hklBez = rs.getString("hklBez")
        liResult.append(taxClass)
        liResult.append(hklBez)
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" gethklTaxClassInfo() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    liResult
  } //end of gethklTaxClassInfo	

  /*
	 * set  the split information at store level
	 */
  def setIsSplitAllowedAndMaxSplitInfo(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {

    var pStmt: PreparedStatement = null
    var maxSplitPreStmt: PreparedStatement = null
    try {

      pStmt = con.prepareStatement(isSplitAllowedQry.toString())
      maxSplitPreStmt = con.prepareStatement(maxSplitAtArtLevelQry.toString())

      log.debug(" isSplitAllowedQry.toString():" + isSplitAllowedQry.toString())
      log.debug(" maxSplitAtArtLevelQry.toString():" + maxSplitAtArtLevelQry.toString())
      hmSQrdInf.foreach(eleArt => {
        val liSplit = getIsSplitAllowed(params.storeHierLfd, con, pStmt, params)

        if (liSplit.size >= 1) {
          val isSplitAllowed = (if (liSplit(0) == 0) false else true)
          eleArt._2.isSplitAllowed_=(isSplitAllowed)
          if (isSplitAllowed) {
            val maxSpiltAllowed = getMaxSplitAllowed(eleArt._2.artNr, eleArt._2.varNr, con, maxSplitPreStmt, params)
            eleArt._2.maxSplitAtArtLevel_=(maxSpiltAllowed)
          }
        }
      }) // end of article
    } catch {
      case sqlE: SQLException => {
        log.error("setIsSplitAllowedAndMaxSplitInfo() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setIsSplitAllowedAndMaxSplitInfo() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (maxSplitPreStmt != null) maxSplitPreStmt.close()
    } //end of finally
  } // end of setIsSplitAllowedAndMaxSplitInfo 

  /**
   * To get    the split information at store level
   */
  def getIsSplitAllowed(storeHierLfd: String, con: Connection, pStmt: PreparedStatement, params: StoreQtySelectedFilterEntity): ListBuffer[Int] = {
    var liResult = new ListBuffer[Int]()
    var rs: java.sql.ResultSet = null
    var kz_liefersplit = 0
    try {
      pStmt.setDate(1, DateUtil.toSqlDate(params.ordDay))
      pStmt.setInt(2, storeHierLfd.toInt)

      rs = pStmt.executeQuery()
      while (rs.next()) {
        kz_liefersplit = rs.getInt("kz_liefersplit")
        liResult.append(kz_liefersplit)

      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getisSplitAllowed() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    //liResult.append(1) --For testing
    liResult
  } //end of getisSplitAllowed

  /**
   * To get    the maximu split aat article level
   */
  def getMaxSplitAllowed(artNr: Int, varNr: Int, con: Connection, pStmt: PreparedStatement, params: StoreQtySelectedFilterEntity): Int = {
    var maxSplit = 0
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setDate(1, DateUtil.toSqlDate(params.ordDay))
      pStmt.setInt(2, artNr)
      pStmt.setInt(3, varNr)

      rs = pStmt.executeQuery()
      while (rs.next()) {
        maxSplit = rs.getInt("maxSplit")
        if (rs.wasNull()) maxSplit = 0

      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getMaxSplitAllowed() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    //maxSplit = 2 --For testing
    maxSplit
  } //end of getisSplitAllowed	

  /*
	 * set  the promotion information at store level
	 */
  /*def setPromotionInfo(params: StoreQtySelectedFilterEntity,hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity],con: Connection)= {
    var pStmt:PreparedStatement = null
		 try{
      pStmt = con.prepareStatement(isPromoAllowedQry.toString())
		     log.debug(" isPromoAllowedQry.toString():"+isPromoAllowedQry.toString())
		     hmSQrdInf.foreach(eleArt => {
			        val result = getIsPromotionAllowed(eleArt._2.artNr,eleArt._2.varNr,eleArt._2.gebiNr, params.storeHierLfd,con,pStmt)
			        if(result !=0 ) eleArt._2.isPromotionActive_=(true) else eleArt._2.isPromotionActive_=(false)
 			 })// end of article
		    }catch {
		    	case sqlE:SQLException => { 
				log.error("setPromotionInfo() failed:" ,sqlE)
				throw sqlE
		    	}
		    	case e:Exception => {
		 		log.error("setPromotionInfo() failed:" ,e)
				throw e
		    	}
	     	} finally {
	     		if (pStmt != null) pStmt.close()
	     	}//end of finally
  } // end of setPromotionInfo 

*/
  /*IM22116318  setting promo list to each article in store level and promo active check*/
  def setPromotionInfo(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], isFromRefresh: Boolean = false, con: Connection) = {
    var artList = ListBuffer[StoreQtyArticleEntity]()
    if (!isFromRefresh) promoArtEntityList = new PromotionInfoGlue().getArtPormoListSQ(params.storeHierLfd.toInt, hmSQrdInf.values.toList, params.puar.toInt)
    if (!promoArtEntityList.isEmpty) {
      hmSQrdInf.foreach(eleArt => {
        val artPromoList = promoArtEntityList.filter(ele => ele.avg == eleArt._2.avg)
        eleArt._2.isPromotionActive = artPromoList.filter(ele => (params.ordDay.getTime >= ele.validFrom.getTime() && params.ordDay.getTime <= ele.validTo.getTime())).size > 0
		val promotionlist = artPromoList.filter(ele => (params.ordDay.getTime >= ele.validFrom.getTime() && params.ordDay.getTime <= ele.validTo.getTime()))
        if (promotionlist.size > 0) {
          eleArt._2.isPromotionActive = true
          eleArt._2.vkSellPrice_=(promotionlist.head.promotionPrice)
          eleArt._2.promoType_=(promotionlist.head.promoType)
        }
      })
    }
  }

  /**
   * To get    the split information at store level
   */
  def getIsPromotionAllowed(artNr: Int, varNr: Int, gebiNr: Int, storeHierLfd: String, con: Connection, pStmt: PreparedStatement): Int = {
    var rs: java.sql.ResultSet = null
    var cnt = 0
    var promoId = -1
    try {
      pStmt.setDate(1, DateUtil.getCurrentDate())
      pStmt.setDate(2, DateUtil.getCurrentDate())
      pStmt.setDate(3, DateUtil.getCurrentDate())

      pStmt.setInt(4, artNr)
      pStmt.setInt(5, varNr)
      pStmt.setInt(6, gebiNr)
      pStmt.setInt(7, storeHierLfd.toInt)

      rs = pStmt.executeQuery()
      while (rs.next()) {
        cnt = rs.getInt("cnt")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getIsPromotionAllowed() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()
    }
    cnt
  } //end of getIsPromotionAllowed	

  /*
	 * set the  buyingBdlQty ,salesBdl and buyingBdl
	 */
  def getExistingSQArtEntities(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {
    var prst: PreparedStatement = null
    var rs: ResultSet = null

    try {

      val Query = getExistingOrdCmplQry(params)
      log.debug(" getExistingOrdCmplQry:" + Query.toString())
      val prst = con.prepareStatement(Query.toString())
      log.debug("  params.ordCutOffTime:" + params.ordCutOffTime)

      prst.setInt(1, params.storeHierLfd.toInt)
      prst.setDate(2, DateUtil.toSqlDate(params.ordDay))
      rs = prst.executeQuery()

      while (rs.next()) {

        var artNr = rs.getInt("artNr")
        var varNr = rs.getInt("varNr")
        var gebiNr = rs.getInt("gebiNr")
        var ordQty = rs.getFloat("ordQty")
        var ordQty2 = rs.getFloat("ordQty2")
        var ordQty3 = rs.getFloat("ordQty3")
        var ordQty4 = rs.getFloat("ordQty4")

        var projArtId = rs.getInt("projArtId")
        var vkMenge = rs.getInt("vkMenge")
        var vkGegiNr = rs.getInt("vkGegiNr")
        var storeOrdPos = rs.getInt("storeOrdPos")
        var cutOffTime = rs.getInt("cutOffTime")
        var delDay = DateUtil.toUtilDate(rs.getDate("delDay"))
        var comments = Option(rs.getString("comments"))

        var ordStatus = rs.getString("ordStatus")

        var parentId = rs.getLong("parentId")
        var markt_bestell_nr = rs.getLong("markt_bestell_nr")

        /* 
				 * Prepare the article id, which will be used as unique key 
				 */
        var artID = new ArtVarGeb(artNr, varNr, gebiNr)

        if (hmSQrdInf.contains(artID) && hmSQrdInf.get(artID).get.flowType != RootAppConstants.DSD_TYP) {
          var artEnty = hmSQrdInf.get(artID).get
          artEnty.comments_=(comments)
          artEnty.isMMSStoreImport = if(markt_bestell_nr !=0 ) true else false

          artEnty.bestZeit_=(cutOffTime)

          if (cutOffTime == 1) {
            artEnty.delDay1_=(delDay)
            artEnty.ordStatus1_=(ordStatus)
            artEnty.splitEnty1.qty1_=(ordQty); artEnty.splitEnty1.pos1_=(storeOrdPos)
            if(artEnty.flowType == RootAppConstants.STAS_TYP && params.storeMultiSplit)
            { 
            //					    if (storeOrdPos ==2 ) { artEnty.splitEnty1.qty2_=(ordQty); artEnty.splitEnty1.pos2_=(storeOrdPos) }
            //					    if (storeOrdPos ==3 ) { artEnty.splitEnty1.qty3_=(ordQty); artEnty.splitEnty1.pos3_=(storeOrdPos)}
            //					    if (storeOrdPos ==4 ) { artEnty.splitEnty1.qty4_=(ordQty); artEnty.splitEnty1.pos4_=(storeOrdPos)}
            artEnty.splitEnty1.qty2_=(ordQty2); artEnty.splitEnty1.pos2_=(storeOrdPos);artEnty.multiordQty2_=(ordQty2)
            artEnty.splitEnty1.qty3_=(ordQty3); artEnty.splitEnty1.pos3_=(storeOrdPos);artEnty.multiordQty3_=(ordQty3)
           	artEnty.splitEnty1.qty4_=(ordQty4); artEnty.splitEnty1.pos4_=(storeOrdPos);artEnty.multiordQty4_=(ordQty4)
           
            }
            artEnty.parentId1_=(parentId)
            log.debug(" entity 1:: qty1:" + artEnty.splitEnty1.qty1 + " qty2:" + artEnty.splitEnty1.qty2 + " qty3:" + artEnty.splitEnty1.qty3 + " qty4:" + artEnty.splitEnty1.qty4)
            artEnty.ordQty1_=(artEnty.splitEnty1.qty1)
            
          }

          if (cutOffTime == 2) {
            artEnty.delDay2_=(delDay)
            artEnty.ordStatus2_=(ordStatus)
            artEnty.splitEnty2.qty1_=(ordQty); artEnty.splitEnty2.pos1_=(storeOrdPos)
            if(artEnty.flowType == RootAppConstants.STAS_TYP && params.storeMultiSplit)
            { 
            
            //					    if (storeOrdPos ==2 ) { artEnty.splitEnty1.qty2_=(ordQty); artEnty.splitEnty1.pos2_=(storeOrdPos) }
            //					    if (storeOrdPos ==3 ) { artEnty.splitEnty1.qty3_=(ordQty); artEnty.splitEnty1.pos3_=(storeOrdPos)}
            //					    if (storeOrdPos ==4 ) { artEnty.splitEnty1.qty4_=(ordQty); artEnty.splitEnty1.pos4_=(storeOrdPos)}
            artEnty.splitEnty2.qty2_=(ordQty2); artEnty.splitEnty2.pos2_=(storeOrdPos);artEnty.multiordQty22_=(ordQty2)
            artEnty.splitEnty2.qty3_=(ordQty3); artEnty.splitEnty2.pos3_=(storeOrdPos);artEnty.multiordQty23_=(ordQty3)
           	artEnty.splitEnty2.qty4_=(ordQty4); artEnty.splitEnty2.pos4_=(storeOrdPos);artEnty.multiordQty24_=(ordQty4)
           
            }
            artEnty.parentId2_=(parentId)
            log.debug(" entitye 2:: qty1:" + artEnty.splitEnty2.qty1 + " qty2:" + artEnty.splitEnty2.qty2 + " qty3:" + artEnty.splitEnty2.qty3 + " qty4:" + artEnty.splitEnty2.qty4)

            artEnty.ordQty2_=(artEnty.splitEnty2.qty1)
            }
        } // end of contains check 	   	
      } // end of while loop

    } catch {
      case sqlE: SQLException => {
        log.error("getExistingSQArtEntities() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getExistingSQArtEntities() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
    } //end of finally
  } // end of getExistingSQArtEntities   

  /**
   * To get the complete Query for transaction tables based on filter criteria.
   */
  def getExistingOrdCmplQry(filter: StoreQtySelectedFilterEntity): String = {
    var resultQuery = ""

    if (filter != null) {
      resultQuery = (sqExisstingOrdQry) + filter.getWhereClauseForExistingOrds

    }
    resultQuery
  } //end of getArtDCSuppOrdCmplQry
  
  
  
  
  /* 
     * Preparation of filtered artikels 
     */
  def getFilterArticleInfoForResult(params: StoreQtySelectedFilterEntity, hmSQArtEntities: HashMap[ArtVarGeb, StoreQtyArticleEntity]): HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var hmResult = new HashMap[ArtVarGeb, StoreQtyArticleEntity]
    hmResult =hmSQArtEntities

    /*
	     *Filtered article based on the  artDesc 
	     * 
	     */
    if (params.artDesc != null && !params.artDesc.equals("")) {
      hmResult = getArtBsdOnArtDescSearchForResult(params.artDesc, hmResult) // pass hmResult as parameter
    }

    /*
	     * Filtered artikels based on the  sgNo 
	     */
    if (params.sgNr != null && !params.sgNr.equals("")) {
      hmResult = getArtBsdOnsgNoSearchForResult(UFMUtils.doSplit(params.sgNr), hmResult) // pass hmResult as parameter
    }

    /*
	     * Filtered artikels based on the  subSysNr 
	     * 
	     */
    if (params.subSysNr != null && !params.subSysNr.equals("")) {
      hmResult = getArtBsdOnsubSysNrSearchForResult(UFMUtils.doSplit(params.subSysNr), hmResult) // pass hmResult as parameter
    }
    
     /*
	     * Filtered artikels based on the dcNr 
	     * 
	     */
    if (params.dcNr != null && !params.dcNr.equals("")) {
      hmResult = getArtBsdOnDcNrSearchForResult(UFMUtils.doSplit(params.dcNr), hmResult) // pass hmResult as parameter
    }

    /*
	     *Filtered article based on the  MerchandiseGroup 
	     * 
	     */
    if (params.merGroupId != null && !params.merGroupId.equals("")) {
      hmResult = getArtBsdOnMerchandiseGroupSearchForResult(params.merGroupId, hmResult) // pass hmResult as parameter
    }

    /*
       *Filtered article based on the  Flowtype
       * 
       */

    if (params.flowType != null && !params.flowType.equals("")) {

      hmResult = getArtBsdOnFlowtypeSearchForResult(params.flowType, hmResult) // pass hmResult as parameter
    }

    hmResult
  } //end of getFilterArticleInfoForResult

  /* 
     * Preparation of filtered artikels 
     */
  def getFilterArticleInfo(params: StoreQtySelectedFilterEntity, artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
    var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]

    /*
	     * Filtered artikels based on the puar.Assuming PUAR always mandatory
	     */
    hmResult = getPuarArtikels(params.puar, artMD)

    /*
		* Filtered artikels based on the  article NUmber
	    */
    if (params.artNr != null && !params.artNr.equals("")) {
      hmResult = getArtBsdOnArtNoSearch(UFMUtils.doSplit(params.artNr), hmResult) // pass hmResult as parameter
    }

    /*
	     *Filtered article based on the  artDesc 
	     * 
	     */
    if (params.artDesc != null && !params.artDesc.equals("")) {
      hmResult = getArtBsdOnArtDescSearch(params.artDesc, hmResult) // pass hmResult as parameter
    }

    /*
	     * Filtered artikels based on the  sgNo 
	     */
    if (params.sgNr != null && !params.sgNr.equals("")) {
      hmResult = getArtBsdOnsgNoSearch(UFMUtils.doSplit(params.sgNr), hmResult) // pass hmResult as parameter
    }

    /*
	     * Filtered artikels based on the  subSysNr 
	     * 
	     */
    if (params.subSysNr != null && !params.subSysNr.equals("")) {
      hmResult = getArtBsdOnsubSysNrSearch(UFMUtils.doSplit(params.subSysNr), hmResult) // pass hmResult as parameter
    }

    /*
	     *Filtered article based on the  MerchandiseGroup 
	     * 
	     */
    if (params.merGroupId != null && !params.merGroupId.equals("")) {
      hmResult = getArtBsdOnMerchandiseGroupSearch(params.merGroupId, hmResult) // pass hmResult as parameter
    }

    /*
       *Filtered article based on the  Flowtype
       * 
       */

    if (params.flowType != null && !params.flowType.equals("")) {

      hmResult = getArtBsdOnFlowtypeSearch(params.flowType, hmResult) // pass hmResult as parameter
    }

    hmResult
  } //end of getFilterArticleInfo

  /* 
	* Get the valid articles based on subSysNr, search from MD
	*/
  def getArtBsdOnsubSysNrSearch(subSysNr: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
    var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
    if (subSysNr != null && subSysNr.trim() != "") {
      val arrsubSysNr: Array[String] = if (subSysNr.contains(',')) subSysNr.split(',')
      else Array("")
      if (subSysNr.contains(',')) {
        for (x <- arrsubSysNr) {
          if (checkIfNumber(x)) {
            artMD.foreach(ele => if (ele._2.subSysNr == x.toInt) {
              hmResult += (ele._1 -> ele._2) // add to the map
            })
          }
        }
      } else {
        if (checkIfNumber(subSysNr)) {
          artMD.foreach(ele => if (ele._2.subSysNr == subSysNr.toInt) {
            hmResult += (ele._1 -> ele._2) // add to the map
          })
        }
      }
    }
    //log.debug("filtered list size:  "+hmResult.size)
    hmResult
  } //end of getArtBsdOnsubSysNrSearch		
  
  
  /* 
	* Get the valid articles based on subSysNr, search from MD
	*/
  def getArtBsdOnsubSysNrSearchForResult(subSysNr: String, hmSQArtEntities: HashMap[ArtVarGeb, StoreQtyArticleEntity]): HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var hmResult = new HashMap[ArtVarGeb, StoreQtyArticleEntity]
    if (subSysNr != null && subSysNr.trim() != "") {
      val arrsubSysNr: Array[String] = if (subSysNr.contains(',')) subSysNr.split(',')
      else Array("")
      if (subSysNr.contains(',')) {
        for (x <- arrsubSysNr) {
          if (checkIfNumber(x)) {
            hmSQArtEntities.foreach(ele => if (ele._2.subSysNr == x.toInt) {
              hmResult += (ele._1 -> ele._2) // add to the map
            })
          }
        }
      } else {
        if (checkIfNumber(subSysNr)) {
          hmSQArtEntities.foreach(ele => if (ele._2.subSysNr == subSysNr.toInt) {
            hmResult += (ele._1 -> ele._2) // add to the map
          })
        }
      }
    }
    //log.debug("filtered list size:  "+hmResult.size)
    hmResult
  } //end of getArtBsdOnsubSysNrSearch
  
  
  /* 
	* Get the valid articles based on dcNr, search from MD
	*/
  def getArtBsdOnDcNrSearchForResult(dcNr: String, hmSQArtEntities: HashMap[ArtVarGeb, StoreQtyArticleEntity]): HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var hmResult = new HashMap[ArtVarGeb, StoreQtyArticleEntity]
    if (dcNr != null && dcNr.trim() != "") {
      val arrDcNr: Array[String] = if (dcNr.contains(',')) dcNr.split(',')
      else Array("")
      if (dcNr.contains(',')) {
        for (x <- arrDcNr) {
          if (checkIfNumber(x)) {
            hmSQArtEntities.foreach(ele => if (ele._2.flowType.equalsIgnoreCase(RootAppConstants.DSD_TYP) || ele._2.dcNr == x.toInt) {
              hmResult += (ele._1 -> ele._2) // add to the map
            })
          }
        }
      } else {
        if (checkIfNumber(dcNr)) {
          hmSQArtEntities.foreach(ele => if (ele._2.flowType.equalsIgnoreCase(RootAppConstants.DSD_TYP) || ele._2.dcNr == dcNr.toInt) {
            hmResult += (ele._1 -> ele._2) // add to the map
          })
        }
      }
    }
    //log.debug("filtered list size:  "+hmResult.size)
    hmResult
  } //end of getArtBsdOndcNrSearch

  /* 
	* Get the valid articles based on puar, search from MD
	*/
  def getPuarArtikels(puar: String, artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
    var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
    artMD.foreach(ele => if (ele._2.eksg == puar.toInt) {
      hmResult += (ele._1 -> ele._2) // add to the map
    })
    //log.debug("filterrd list size:  "+hmResult.size)
    hmResult
  } //end of getPuarArtikels

  /* 
	* Get the valid articles based on project id, search from MD
	*/
  def getArtBsdOnPrjIdSearch(projectID: Int, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
    var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
    artMD.foreach(ele => if (ele._2.projId == projectID) {
      hmResult += (ele._1 -> ele._2) // add to the map
    })
    //log.debug("filterrd list size:  "+hmResult.size)
    hmResult
  } //end of getArtBsdOnPrjidSearch

  /* 
	 * Get the valid articles based on sgNo, search from MD
	 */
  def getArtBsdOnsgNoSearch(sgNr: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
    var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
    if (sgNr != null && sgNr.trim() != "") {
      val arrSg: Array[String] = if (sgNr.contains(',')) sgNr.split(',')
      else Array("")
      if (sgNr.contains(',')) {
        for (x <- arrSg) {
          if (checkIfNumber(x)) {
            artMD.foreach(ele => if (ele._2.sgNr == x.toInt) {
              hmResult += (ele._1 -> ele._2) // add to the map
            })
          }
        }
      } else {
        if (checkIfNumber(sgNr)) {
          artMD.foreach(ele => if (ele._2.sgNr == sgNr.toInt) {
            hmResult += (ele._1 -> ele._2) // add to the map
          })
        }
      }
    }
    //log.debug("filtered list size:  "+hmResult.size)
    hmResult
  } //end of getArtBsdOnsgNoSearch		
  
   /* 
	 * Get the valid articles based on sgNo, search from MD
	 */
  def getArtBsdOnsgNoSearchForResult(sgNr: String, hmSQArtEntities: HashMap[ArtVarGeb, StoreQtyArticleEntity]): HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var hmResult = new HashMap[ArtVarGeb, StoreQtyArticleEntity]
    if (sgNr != null && sgNr.trim() != "") {
      val arrSg: Array[String] = if (sgNr.contains(',')) sgNr.split(',')
      else Array("")
      if (sgNr.contains(',')) {
        for (x <- arrSg) {
          if (checkIfNumber(x)) {
            hmSQArtEntities.foreach(ele => if (ele._2.sortGrpNr == x.toInt) {
              hmResult += (ele._1 -> ele._2) // add to the map
            })
          }
        }
      } else {
        if (checkIfNumber(sgNr)) {
          hmSQArtEntities.foreach(ele => if (ele._2.sortGrpNr == sgNr.toInt) {
            hmResult += (ele._1 -> ele._2) // add to the map
          })
        }
      }
    }
    //log.debug("filtered list size:  "+hmResult.size)
    hmResult
  } //end of getArtBsdOnsgNoSearch	

  /* 
	 * Get the valid articles based on article numbers, search from MD
	 */
  def getArtBsdOnArtNoSearch(artli: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {

    var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
    if (artli != null && artli.trim() != "") {
      val arrArtikel: Array[String] = if (artli.contains(',')) artli.split(',')
      else Array("")
      if (artli.contains(',')) {
        for (x <- arrArtikel) {
          if (checkIfNumber(x)) {
            artMD.foreach(ele => if (ele._2.artno == x.toInt) {
              hmResult += (ele._1 -> ele._2) // add to the map
            })
          }
        }
      } else {
        if (checkIfNumber(artli)) {
          artMD.foreach(ele => if (ele._2.artno == artli.toInt) {
            hmResult += (ele._1 -> ele._2) // add to the map
          })
        }
      }
    }
    //log.debug("filterrd list size:  "+hmResult.size)
    hmResult
  } //end of getArtBsdOnArtNocSearch	

  /*
	 * checking the number validity
	 */
  def checkIfNumber(str: String): Boolean = {
    try {
      Integer.parseInt(str)
    } catch {
      case ex: NumberFormatException => return false
      case _: NumberFormatException  => return false
    }
    return true
  } // end of checkIfNumber

  /* 
	 * Get the valid articles based on artikel description, search from MD
	 */
  def getArtBsdOnArtDescSearch(artDesc: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
    var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
    /* Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /* Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele._2.articleDescription.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })
      } else if (artDesc.trim().startsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele._2.articleDescription.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })

      } else if (artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")

        artMD.foreach(ele => if (ele._2.articleDescription.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })

      } else {
        var descCriteria = artDesc
        artMD.foreach(ele => if (ele._2.articleDescription.trim.equalsIgnoreCase(descCriteria.trim())) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })
      } // end of else 
    } // end of "artDesc" null check

    hmResult
  } //end of getArtBsdOnArtDescSearch	    
  
  
  
  /* 
	 * Get the valid articles based on artikel description, search from MD
	 */
  def getArtBsdOnArtDescSearchForResult(artDesc: String, hmSQArtEntities: HashMap[ArtVarGeb, StoreQtyArticleEntity]): HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var hmResult = new HashMap[ArtVarGeb, StoreQtyArticleEntity]
    /* Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /* Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        hmSQArtEntities.foreach(ele => if (ele._2.artDesc.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })
      } else if (artDesc.trim().startsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        hmSQArtEntities.foreach(ele => if (ele._2.artDesc.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })

      } else if (artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")

        hmSQArtEntities.foreach(ele => if (ele._2.artDesc.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })

      } else {
        var descCriteria = artDesc
        hmSQArtEntities.foreach(ele => if (ele._2.artDesc.trim.equalsIgnoreCase(descCriteria.trim())) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })
      } // end of else 
    } // end of "artDesc" null check

    hmResult
  } //end of getArtBsdOnArtDescSearch	

  /* 
	 * Get the valid articles based on MerchandiseGroup , search from MD
	 */
  def getArtBsdOnMerchandiseGroupSearch(merGroupId: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
    var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]

    log.debug(" merGroupId:" + merGroupId)
    /* Apply MerchandiseGroup filter, on master list */
    if (merGroupId != null && merGroupId.trim() != "") {

      if (merGroupId.trim().endsWith("/")) {
        artMD.foreach(ele => if (ele._2.merchandiseGroup.trim().toLowerCase.startsWith(merGroupId.trim().toLowerCase)) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })

      } else {
        artMD.foreach(ele => if (ele._2.merchandiseGroup.trim.equalsIgnoreCase(merGroupId.trim().toLowerCase)) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })
      }

    }

    hmResult
  } //end of getArtBsdOnArtDescSearch	
  
  
  
  /* 
	 * Get the valid articles based on MerchandiseGroup , search from MD
	 */
  def getArtBsdOnMerchandiseGroupSearchForResult(merGroupId: String, hmSQArtEntities: HashMap[ArtVarGeb, StoreQtyArticleEntity]): HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var hmResult = new HashMap[ArtVarGeb, StoreQtyArticleEntity]

    log.debug(" merGroupId:" + merGroupId)
    /* Apply MerchandiseGroup filter, on master list */
    if (merGroupId != null && merGroupId.trim() != "") {

      if (merGroupId.trim().endsWith("/")) {
        hmSQArtEntities.foreach(ele => if (ele._2.merchGrp.trim().toLowerCase.startsWith(merGroupId.trim().toLowerCase)) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })

      } else {
        hmSQArtEntities.foreach(ele => if (ele._2.merchGrp.trim.equalsIgnoreCase(merGroupId.trim().toLowerCase)) {
          hmResult += (ele._1 -> ele._2) // add to the map
        })
      }

    }

    hmResult
  } //end of getArtBsdOnArtDescSearch	
  
  
  
  /* 
   * Get the valid articles based on Flowtype, search from MD
   */
  def getArtBsdOnFlowtypeSearchForResult(flowType: String, hmSQArtEntities: HashMap[ArtVarGeb, StoreQtyArticleEntity]): HashMap[ArtVarGeb, StoreQtyArticleEntity] = {

    var hmResult = new HashMap[ArtVarGeb, StoreQtyArticleEntity]
    hmResult=hmSQArtEntities
    /*if (flowType != null && flowType == RootAppConstants.BBXD_TYP) {

      hmResult = artMD.filter(ele => ele._2.additionalArtInfo.assortType == RootAppConstants.BBXD || ele._2.additionalArtInfo.assortType == RootAppConstants.BBXDAUTO) // add to the map

    } else */
      if (flowType != null && flowType == RootAppConstants.STAS_TYP) {

      hmResult = hmSQArtEntities.filter(_._2.flowType == RootAppConstants.STAS_TYP)

    } else if (flowType != null && flowType == RootAppConstants.BBXD_DSD_TYP) {

      hmResult = hmSQArtEntities.filter(_._2.flowType == RootAppConstants.BBXD_DSD_TYP)

    } else if (flowType != null && flowType == RootAppConstants.DSD_TYP) {

      hmResult = hmSQArtEntities.filter(_._2.flowType == RootAppConstants.DSD_TYP)

    }

    hmResult
  } //end of  getArtBsdOnFlowtypeSearch

  /* 
   * Get the valid articles based on Flowtype, search from MD
   */
  def getArtBsdOnFlowtypeSearch(flowType: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {

    var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
    hmResult=artMD
    /*if (flowType != null && flowType == RootAppConstants.BBXD_TYP) {

      hmResult = artMD.filter(ele => ele._2.additionalArtInfo.assortType == RootAppConstants.BBXD || ele._2.additionalArtInfo.assortType == RootAppConstants.BBXDAUTO) // add to the map

    } else */
      if (flowType != null && flowType == RootAppConstants.STAS_TYP) {

      hmResult = artMD.filter(_._2.additionalArtInfo.assortType == RootAppConstants.STAS)

    } else if (flowType != null && flowType == RootAppConstants.BBXD_DSD_TYP) {

      hmResult = artMD.filter(_._2.additionalArtInfo.assortType == RootAppConstants.BBXDDSD)

    } else if (flowType != null && flowType == RootAppConstants.DSD_TYP) {

      hmResult = artMD.filter(_._2.additionalArtInfo.assortType == RootAppConstants.DSD)

    }

    hmResult
  } //end of  getArtBsdOnFlowtypeSearch

  /* 
   * Get the valid articles based on promotion, search from MD
   */
  def getArtBsdOnPromotionSearch(promo: String, hmSQArtEntities: HashMap[ArtVarGeb, StoreQtyArticleEntity]): HashMap[ArtVarGeb, StoreQtyArticleEntity] = {

    var promoArt = new HashMap[ArtVarGeb, StoreQtyArticleEntity]

    if (promo != null && promo == RootAppConstants.ON_Promotion) {

      promoArt.++=(hmSQArtEntities.filter(ele => ele._2.isPromotionActive == true))

    } else if (promo != null && promo == RootAppConstants.NOT_ON_Promotion) {

      promoArt.++=(hmSQArtEntities.filter(ele => ele._2.isPromotionActive == false))

    } else promoArt.++=(hmSQArtEntities)

    promoArt
  } // end of getArtBsdOnPromotionSearch

  /*Get the valid artcles based on CommercialSupplier, search from MD*/
  def getArtBsdOnCommSuppSearch(commSupp: String, hmSQArtEntities: HashMap[ArtVarGeb, StoreQtyArticleEntity]): HashMap[ArtVarGeb, StoreQtyArticleEntity] = {

    var supp = new HashMap[ArtVarGeb, StoreQtyArticleEntity]

    if (commSupp != null && commSupp.trim() != "") {

      for (x <- commSupp.split(",")) {

        if (checkIfNumber(x)) {

          hmSQArtEntities.foreach(ele =>{
            if (ele._2.commSupp.split(",").contains(x)) {

            supp += (ele._1 -> ele._2)
          }
            if(ele._2.flowType == "DSD" && ele._2.dcNr == x.toInt)
              supp += (ele._1 -> ele._2)
          })
        }
      }

    } else supp.++=(hmSQArtEntities)

    supp

  } // End Of getArtBsdOnCommSuppSearch

   def getStoreArtEntities(params: StoreQtySelectedFilterEntity, artMD: scala.collection.mutable.HashMap[ArtVarGeb, ArticleInfoEntity], con: Connection): scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var hmResults = new scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity]
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    var preparedArtInfo=""
    val mandCodeValues = getAsstCodeValues.get(params.puar.toInt)
    val mandType = mandCodeValues.map(ele => ele._2).get
    try {
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
      /**
        * Inserting filtered artikels into temp table and
        * joining with the artikel supplier master data tables
        */
      artMD.foreach(ele => {
        val artNr = ele._2.artno
        val varNr = ele._2.varno
        val gebiNr = ele._2.gbno

        prstIns.setInt(1, artNr)
        prstIns.setInt(2, varNr)
        prstIns.setInt(3, gebiNr)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      prstIns.clearParameters()
      if(mandType == "ASSCD") preparedArtInfo = qry4PreparedArtInfo + params.getWhereClause() + qry4DSD + params.getWhereClauseForAssortCodes()
      else if(mandType == "ACL") preparedArtInfo= qry4ACLPreparedArnfo + params.getWhereClause() + qry4ACLDSD + params.getWhereClauseForACLCodes()
      log.debug("Query for preparedArtInfo:" + preparedArtInfo)
      prst = con.prepareStatement(preparedArtInfo)
      prst.setDate(1, DateUtil.toSqlDate(params.ordDay))
      prst.setString(2, RootAppConstants.STATUS_IWO)
      prst.setDate(3, DateUtil.getCurrentDate())
      prst.setInt(4, params.puar.toInt)
      prst.setInt(5, RootApp.vl_HierLfd)
      prst.setInt(6, params.storeHierLfd.toInt)
      prst.setDate(7, DateUtil.toSqlDate(params.ordDay))
      prst.setInt(8, getEksgId(params.puar.toInt, con))
      prst.setInt(9, params.storeHierLfd.toInt)
      prst.setDate(10, DateUtil.toSqlDate(params.ordDay))
      if(mandType == "ACL")prst.setInt(11, params.storeHierLfd.toInt)

      log.debug("Start  sqArtQuery ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.debug("End  sqArtQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {
        val projId = rs.getLong("projId")
        val projectArtId = rs.getLong("projectArtId")
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val gebiNr = rs.getInt("gebiNr")
        val dcNr = rs.getInt("dcNr")
        val cutoffTime = rs.getInt("erste_zweite_lief_kz")
        val delDay = rs.getDate("liefer_dat")
        val ord_Typ = rs.getString("BESTELL_TYP")
         val asst_Code=rs.getString("ASS_CODE")
        /* Prepare the article id, which will be used as unique key */
        val artID = new ArtVarGeb(artNr, varNr, gebiNr)
        hmResults.get(artID) match {
          case Some(art) => {
            if (cutoffTime == 1){
            art.delDay1_=(delDay)
            if(art.flowType == "DSD") {art.ordNo1_=(rs.getLong("ORDNO")); art.ordQty1_=(rs.getFloat("ordQty")); art.ordStatus1_=(rs.getString("ordstatus"))}
          }
          else if (cutoffTime == 2) {
              art.delDay2_=(delDay)
            if(art.flowType == "DSD") {art.ordNo2_=(rs.getLong("ORDNO")); art.ordQty2_=(rs.getFloat("ordQty")); art.ordStatus2_=(rs.getString("ordstatus"))}
          } 
          }
          case None => {
            if (artMD.contains(artID)) {
                var entity = StoreQtyArticleEntity(
                artMD.get(artID).get.artno, artMD.get(artID).get.varno, artMD.get(artID).get.gbno, artMD.get(artID).get.sgNr, artMD.get(artID).get.subSysNr, artMD.get(artID).get.articleDescription, artMD.get(artID).get.varDescription, dcNr, projId //artMD.get(artID).get.projId  :QC17509
                , projectArtId // artMD.get(artID).get.projektartikelId :QC17509
              )
              entity.flowType_=(artMD.get(artID).get.additionalArtInfo.assortType match { case 0 | 1 => "BBXD"; case 2 => "STAS"; case 3 => "BBXD_DSD"; case 4 => if ((ord_Typ != null) && (ord_Typ == "BBST")) "BBXD" else ord_Typ; case _ => "" })
              entity.merchGrp_=(artMD.get(artID).get.merchandiseGroup)
              entity.asstCode_=(asst_Code) 
              if (cutoffTime == 1) { entity.delDay1_=(delDay)
                if(entity.flowType == "DSD") {entity.ordNo1_=(rs.getLong("ORDNO")); entity.ordQty1_=(rs.getFloat("ordQty")); entity.ordStatus1_=(rs.getString("ordstatus"))}
              } else if (cutoffTime == 2) {entity.delDay2_=(delDay)
                if(entity.flowType == "DSD") {entity.ordNo2_=(rs.getLong("ORDNO")); entity.ordQty2_=(rs.getFloat("ordQty")); entity.ordStatus2_=(rs.getString("ordstatus"))}
              }
              entity.skuBdl_=(rs.getInt("SKU"))
              entity.salesBdl_=(artMD.get(artID).get.additionalArtInfo.vkGebiNr)
              entity.setKgPiece_=(artMD.get(artID).get.kgpiece) //UFM-446
              entity.setCfaNumber_=(artMD.get(artID).get.cfaNumber)
              hmResults += (artID -> entity)

            }
          }
        } // end of if
      } //end of while
      
      hmResults = hmResults.filter(ele=> artMD.contains(ele._1))
      
      log.info("setting artDcStoreData Started")
      var artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap()
      var mdResult = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode == 0 && ele.hierLfd == params.storeHierLfd.toInt))
        .groupBy(ele=> (ele.avg,ele.dcId))
      hmResults.foreach(artEle => {
        mdResult.get((artEle._1, artEle._2.dcNr)).headOption match {
          case Some(x) => //{artEle._2.salesBdl_=(x.head.vkBdlNr)}
          case _ => {
            if (artEle._2.flowType != "DSD")
              hmResults.remove(artEle._1)

          }
        }
        if (artEle._2.delDay1 == null && artEle._2.delDay2 != null) hmResults.remove(artEle._1)
      })
      if(params.blockArtList!= null && params.blockArtList.equals("Yes")){
        if(params.ordDay.compareTo(today)<=0){
	  val mandCode = mandCodeValues.map(ele => ele._1).get
     hmResults.++=(getStoreArtEntities4NoNR(params, artMD,artDcStInfoMap, con,mandType,mandCode,hmResults))     
     hmResults.++=(getStoreArtEntities4NoNROpenOrders(params, artMD,con,mandType,mandCode,hmResults))
     hmResults.++=(getBC2ArtEntitiesHasOpenOrders(params, artMD,con,mandType,mandCode,hmResults)) // no terminate case 
     hmResults.++=(getBC2ArtEntitiesHasStoc(params, artMD,con,mandType,mandCode,hmResults)) // no terminate case 
 
     /*Get the filtered Articles from the Master Data cache Object*/
      log.info("Start getFilterArticleInfoForResult ...Call=> " + System.currentTimeMillis())
      hmResults = getFilterArticleInfoForResult(params, hmResults)
        }
        }
    } catch {
      case sqlE: SQLException => {
        log.error("getStoreArtEntities () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getStoreArtEntities() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
    } //end of try

    hmResults

  } //end of getStoreArtEntities
   
    def getAsstcodes4NoNR(params: StoreQtySelectedFilterEntity,list:scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity],con: Connection,mandCode:String): scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity] = {  
    var hmResults = new scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity]
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {
     
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI_SUPP (art_nr,var ,gebi_nr) values( ?,?,?)")
      
        /*  Inserting filtered artikels into temp table and
          joining with the artikel supplier master data tables*/
       
      list.foreach(ele => {

        prstIns.setInt(1, ele._2.artNr)
        prstIns.setInt(2, ele._2.varNr)
        prstIns.setInt(3, ele._2.gebiNr)
        prstIns.addBatch()
      }) //end of foreach
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
         
      val query =  asstCode4NoNR + params.getWhereClauseForAssortCodes4NoNR(mandCode)
      log.debug("Query for preparedArtInfo:" + query)
      prst = con.prepareStatement(query)  
      prst.setDate(1, DateUtil.toSqlDate(params.ordDay))
      log.debug("Start  sqArtQuery ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.debug("End  sqArtQuery ...  Call=>" + System.currentTimeMillis())
      while(rs.next()){
         val artNr = rs.getInt("art")
         val varNr = rs.getInt("var")
         val gebiNr = rs.getInt("gebi")    
         val asst_Code=if(rs.getString("asst_code") != null) rs.getString("asst_code") else ""
        /* Prepare the article id, which will be used as unique key */
        val artID = new ArtVarGeb(artNr, varNr, gebiNr)
        list.get(artID) match {
            case Some(art) => {
               list.get(artID).get.asstCode_=(asst_Code) 
               hmResults.+= (artID -> list.get(artID).get)
            }    
            case None => {}
         }
        
      }   
    }
    catch {
      case sqlE: SQLException => {
        log.error("getAsstcodes4NoNR () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getAsstcodes4NoNR() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
    } //end of try

    var numExpCheck = false
     if(params.mandArticles!=null){ 
      if(params.mandArticles.equals(RootAppConstants.MANDATORY)) numExpCheck = true
      }
    if (numExpCheck) {
      hmResults
    } else
      list
   }
    
    
    def getAclcodes4NoNR(params: StoreQtySelectedFilterEntity,list:scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity],con: Connection,mandCode:String): scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity] = {  
    var hmResults = new scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity]
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {
    
        prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI_SUPP (art_nr,var ,gebi_nr,lief_nr) values( ?,?,?,?)")
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      list.foreach(ele => {

        prstIns.setInt(1, ele._2.artNr)
        prstIns.setInt(2, ele._2.varNr)
        prstIns.setInt(3, ele._2.gebiNr)
        prstIns.setInt(4, ele._2.dcNr)
        prstIns.addBatch()
      }) //end of foreach
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
  
      
      val query =  aclCode4NoNR + params.getWhereClauseForArtClassCode4NoNR(mandCode)    
      log.debug("Query for preparedArtInfo:" + query)
      prst = con.prepareStatement(query)  
      prst.setDate(1, DateUtil.toSqlDate(params.ordDay))
      log.debug("Start  sqArtQuery ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.debug("End  sqArtQuery ...  Call=>" + System.currentTimeMillis())
      while(rs.next()){
         val artNr = rs.getInt("art")
         val varNr = rs.getInt("var")
         val gebiNr = rs.getInt("gebi")    
         val asst_Code=rs.getString("asst_code")
        /* Prepare the article id, which will be used as unique key */
        val artID = new ArtVarGeb(artNr, varNr, gebiNr)
        list.get(artID) match {
            case Some(art) => {
               list.get(artID).get.asstCode_=(asst_Code) 
               hmResults.+= (artID -> list.get(artID).get)
            }    
            case None => {}
         }
        
      }     
    }
    catch {
      case sqlE: SQLException => {
        log.error("getAclcodes4NoNR () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getAclcodes4NoNR() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
    } //end of try
    var numExpCheck = false
    if(params.mandArticles!=null){ 
      if(params.mandArticles.equals(RootAppConstants.MANDATORY)) numExpCheck = true
      }
    if (numExpCheck) {
      hmResults
    } else
      list
   }
   
def getSKU4NoNR(params: StoreQtySelectedFilterEntity,list:scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity],con: Connection): scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity] = {  
    var hmResults = new scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity]
    hmResults.++=(list)
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {     
     val arts=list.map(ele=>ele._1.artNo).mkString(",")
     val vars=list.map(ele=>ele._1.varNo).mkString(",")
     val gebis=list.map(ele=>ele._1.gebNo).mkString(",")
     val query =  skuQuery(arts,vars,gebis)     
      log.debug("Query for getSKU4NoNR:" + query)
      prst = con.prepareStatement(query)    
      prst.setInt(1, params.storeHierLfd.toInt)   
      prst.setInt(2, getEksgId( params.puar.toInt,con))  
       log.debug("Start  getSKU4NoNR ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.debug("End  getSKU4NoNR ...  Call=>" + System.currentTimeMillis()) 
      while(rs.next()){
         val artNr = rs.getInt("art_nr")
         val varNr = rs.getInt("var")
         val gebiNr = rs.getInt("gebi_nr")    
         val SKU=rs.getInt("SKU")
        /* Prepare the article id, which will be used as unique key */
        
        val artID = new ArtVarGeb(artNr, varNr, gebiNr)
         
        hmResults.get(artID) match {
            case Some(art) => {
               hmResults.get(artID).get.skuBdl_=(SKU) 
            }
            case None => {}
         } 
      }     
    }
    catch {
      case sqlE: SQLException => {
        log.error("getSKU4NoNR () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getSKU4NoNR() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
    } //end of try
    hmResults
   }
   
  /**
   * the articles which are not prepared by night run and article menge>0
   */
    def getStoreArtEntities4NoNR(params: StoreQtySelectedFilterEntity, artMD: scala.collection.mutable.HashMap[ArtVarGeb, ArticleInfoEntity],  artDcStInfoMap: List[ArtDCStoreTreeEntity],con: Connection,mandType:String,mandCode:String, mainMap:HashMap[ArtVarGeb, StoreQtyArticleEntity]): scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var hmResults = new scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity]
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {
     // def artFilter(alias:String) = if(params.artNr != null && !params.artNr.trim().equals("")) s" and $alias.art_nr in (" + UFMUtils.doSplit(params.artNr) + ") " else " "
	  //  val preparedArtInfo = noNightRunQry2Part1 + artFilter("b") + " union all " + noNightRunQry2Part2 + artFilter("oa")
      
val  artFilter = if(params.artNr != null && !params.artNr.trim().equals(""))  "and d.art_nr in (" +UFMUtils.doSplit(params.artNr) + ") "  else " "
          
      val preparedArtInfo = noNightRunStocQuery  + artFilter
	    log.debug("Query for getStoreArtEntities4NoNR:" + preparedArtInfo)
      prst = con.prepareStatement(preparedArtInfo)
      val eksg_xd = getEksgId(params.puar.toInt,con)
      prst.setDate(1,DateUtil.toSqlDate(params.ordDay))
      prst.setInt(2, eksg_xd)
      prst.setInt(3, params.storeHierLfd.toInt)
      
      prst.setDate(4,DateUtil.toSqlDate(params.ordDay))
      prst.setInt(5, params.storeHierLfd.toInt)
      prst.setInt(6, eksg_xd)
      
      prst.setDate(7,DateUtil.toSqlDate(params.ordDay))
      
      prst.setInt(8, eksg_xd)
      prst.setInt(9, params.storeHierLfd.toInt)
      
     
      prst.setDate(10,DateUtil.toSqlDate(params.ordDay))
      prst.setDate(11,DateUtil.toSqlDate(params.ordDay))
      
     
      log.info("Start  getStoreArtEntities4NoNR ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.info("End  getStoreArtEntities4NoNR ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {
        val artNr = rs.getInt("art_nr")
        val varNr = rs.getInt("var")
        val gebiNr = rs.getInt("gebi_nr")
        val flowType = rs.getString("ordTyp")
        val sgNr = rs.getInt("sg_nr")
        val dc = rs.getInt("lagernr")
        val sku = rs.getInt("SKU")     
        val projId = rs.getLong("projId")
        val projectArtId = rs.getLong("projectArtId")

        /* Prepare the article id, which will be used as unique key */
        val artID = new ArtVarGeb(artNr, varNr, gebiNr)
        val dcNr = artDcStInfoMap.filter(ele => (ele.hierLfd == params.storeHierLfd.toInt)).head.dcId
        if (artMD.contains(artID)) {
          var entity = StoreQtyArticleEntity(
            artMD.get(artID).get.artno, artMD.get(artID).get.varno, artMD.get(artID).get.gbno, artMD.get(artID).get.sgNr, artMD.get(artID).get.subSysNr, artMD.get(artID).get.articleDescription, artMD.get(artID).get.varDescription, dcNr, artMD.get(artID).get.projId //:QC17509
            , artMD.get(artID).get.projektartikelId //:QC17509
            )
          entity.flowType_=(artMD.get(artID).get.additionalArtInfo.assortType match { case 0 | 1 => "BBXD"; case 2 => "STAS"; case 3 => "BBXD_DSD"; case 4 => "DSD"; case 5 => "" })
          entity.merchGrp_=(artMD.get(artID).get.merchandiseGroup)
          entity.isFromNightRunNot_=(true)
          entity.salesBdl_=(artMD.get(artID).get.additionalArtInfo.vkGebiNr)
          entity.setKgPiece_=(artMD.get(artID).get.kgpiece)
          entity.skuBdl_=(sku)
          if (!mainMap.contains(artID)) hmResults += (artID -> entity)
        } else {
          
          var entity = StoreQtyArticleEntity(
            artNr, varNr, gebiNr, sgNr, 123, "art  desc", "var desc", dc, projId, projectArtId)
          entity.isFromNightRunNot_=(true)
          entity.flowType_=(flowType)
          entity.setKgPiece_=(1) //UFM-446
          entity.isFromNightRunNot_=(true)
          entity.skuBdl_=(sku)
          entity.salesBdl_=(getVKGebiNr(entity.artNr, entity.varNr, entity.gebiNr, con))
          additionalArtInfoForNotInMemory(entity, params, con)
          if (!mainMap.contains(artID)) hmResults += (artID -> entity)
        }
      }
      if (!hmResults.isEmpty) {
        if (mandType == "ASSCD") hmResults = getAsstcodes4NoNR(params, hmResults, con, mandCode)
        else if (mandType == "ACL") hmResults = getAclcodes4NoNR(params, hmResults, con, mandCode)
        // hmResults= getSKU4NoNR(params,hmResults,con)
      }
      log.info("setting getStoreArtEntities4NoNR Started")
      
     hmResults
    }
     catch {
      case sqlE: SQLException => {
        log.error("getStoreArtEntities4NoNR () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getStoreArtEntities4NoNR() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
    } //end of try

    hmResults

  } //end of getStoreArtEntities4NoNR
    
    
     def getStoreArtEntities4NoNROpenOrders(params: StoreQtySelectedFilterEntity, artMD: scala.collection.mutable.HashMap[ArtVarGeb, ArticleInfoEntity],con: Connection,mandType:String,mandCode:String,mainMap:HashMap[ArtVarGeb, StoreQtyArticleEntity]): scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var hmResults = new scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity]
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {     
      val eksg_xd = getEksgId(params.puar.toInt,con)
      val resultString = params.getOpenOrderNotNRWhereString()
      val preparedArtInfo = openOrdersNoNightunQry1+ resultString._1 + openOrdersNoNightunQry2+ resultString._2+ openOrdersNoNightunQry3 +resultString._3 +openOrdersNoNightunQry4+  resultString._4
      log.debug("Query for getStoreArtEntities4NoNROpenOrders:" + preparedArtInfo)
      prst = con.prepareStatement(preparedArtInfo)
      
      prst.setInt(1, params.storeHierLfd.toInt)
      prst.setInt(2, eksg_xd)     
      prst.setInt(3, params.storeHierLfd.toInt)   
      prst.setInt(4, eksg_xd)
      /*prst.setInt(5, params.storeHierLfd.toInt)
      prst.setInt(6, eksg_xd)      
      prst.setInt(7, eksg_xd)
      prst.setInt(8, params.storeHierLfd.toInt)*/
     
      log.info("Start  getStoreArtEntities4NoNROpenOrders ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.info("End  getStoreArtEntities4NoNROpenOrders ...  Call=>" + System.currentTimeMillis())
 
      while (rs.next()) {
        val projId = rs.getLong("projId")
        val projectArtId = rs.getLong("projectArtId")
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val gebiNr = rs.getInt("gebiNr")
        val dcNr = rs.getInt("dcNr")
        val sgnr = rs.getInt("sgNr")
       // val cutoffTime = rs.getInt("erste_zweite_lief_kz")
        val ord_Typ = rs.getString("ordTyp") 
        val sku = rs.getInt("SKU")
        /* Prepare the article id, which will be used as unique key */
                val artID = new ArtVarGeb(artNr, varNr, gebiNr)
        hmResults.get(artID) match {
          case Some(art) => { /*if (cutoffTime == 1){
            if(art.flowType == "DSD") {art.ordNo1_=(rs.getLong("ordNr")); art.ordQty1_=(rs.getFloat("ordqty")); art.ordStatus1_=(rs.getString("ordstatus"))}
          }
          else if (cutoffTime == 2) {
            if(art.flowType == "DSD") {art.ordNo2_=(rs.getLong("ordNr")); art.ordQty2_=(rs.getFloat("ordqty")); art.ordStatus2_=(rs.getString("ordstatus"))}
          } */}
          case None => {
            if (artMD.contains(artID)) {
              var entity = StoreQtyArticleEntity(
                artMD.get(artID).get.artno, artMD.get(artID).get.varno, artMD.get(artID).get.gbno, artMD.get(artID).get.sgNr, artMD.get(artID).get.subSysNr, artMD.get(artID).get.articleDescription, artMD.get(artID).get.varDescription, dcNr, artMD.get(artID).get.projId //  :QC17509
                ,  artMD.get(artID).get.projektartikelId //:QC17509
              )
               entity.isFromNightRunNot_=(true)
              entity.flowType_=(artMD.get(artID).get.additionalArtInfo.assortType match { case 0 | 1 => "BBXD"; case 2 => "STAS"; case 3 => "BBXD_DSD"; case 4 => if ((ord_Typ != null) && (ord_Typ == "BBST")) "BBXD" else ord_Typ; case _ => "" })
              entity.merchGrp_=(artMD.get(artID).get.merchandiseGroup)
                entity.skuBdl_=(sku)
             /* if (cutoffTime == 1) { 
                if(entity.flowType == "DSD") {entity.ordNo1_=(rs.getLong("ordNr")); entity.ordQty1_=(rs.getFloat("ordqty")); entity.ordStatus1_=(rs.getString("ordstatus"))}
              } else if (cutoffTime == 2) {
                if(entity.flowType == "DSD") {entity.ordNo2_=(rs.getLong("ordNr")); entity.ordQty2_=(rs.getFloat("ordqty")); entity.ordStatus2_=(rs.getString("ordstatus"))}
              }*/
              
              entity.salesBdl_=(artMD.get(artID).get.additionalArtInfo.vkGebiNr)
              entity.setKgPiece_=(artMD.get(artID).get.kgpiece) //UFM-446
              entity.isFromNightRunNot_=(true)
             if(!mainMap.contains(artID)) hmResults += (artID -> entity)

            }
             else{
              var entity = StoreQtyArticleEntity(
                artNr, varNr, gebiNr, sgnr, 123, "", "", dcNr, projId, projectArtId)
              entity.isFromNightRunNot_=(true)
              entity.flowType_=((ord_Typ) match {
                case "BBST" | "RUST"          => "BBXD"
                case "STAS" | "PRED" | "SSSO" => "STAS"
                case "DSD"                    => "DSD"
                case _                        => "" //nothing 
              })
              entity.salesBdl_=(getVKGebiNr(entity.artNr, entity.varNr, entity.gebiNr, con))
              additionalArtInfoForNotInMemory(entity, params, con)
              entity.skuBdl_=(sku)
/*
              if (cutoffTime == 1) {
                if (entity.flowType == "DSD") { entity.ordNo1_=(rs.getLong("ordNr")); entity.ordQty1_=(rs.getFloat("ordqty")); entity.ordStatus1_=(rs.getString("ordstatus")) }
              } else if (cutoffTime == 2) {
                if (entity.flowType == "DSD") { entity.ordNo2_=(rs.getLong("ordNr")); entity.ordQty2_=(rs.getFloat("ordqty")); entity.ordStatus2_=(rs.getString("ordstatus")) }
              }*/

              entity.setKgPiece_=(1) //UFM-446
             if(!mainMap.contains(artID)) hmResults += (artID -> entity)
            }
            
          }
        } // end of if
             
            }     
     
     if(!hmResults.isEmpty){
       if(mandType == "ASSCD")  hmResults = getAsstcodes4NoNR(params,hmResults,con,mandCode)
       else if(mandType == "ACL")  hmResults = getAclcodes4NoNR(params,hmResults,con,mandCode)
       //  hmResults= getSKU4NoNR(params,hmResults,con)
     }      
     hmResults
    }
     catch {
      case sqlE: SQLException => {
        log.error("getStoreArtEntities4NoNROpenOrders () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getStoreArtEntities4NoNROpenOrders() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
    } //end of try

    hmResults

  } //end of getStoreArtEntities4NoNROpenOrders
     
     def getBC2ArtEntitiesHasStoc(params: StoreQtySelectedFilterEntity, artMD: scala.collection.mutable.HashMap[ArtVarGeb, ArticleInfoEntity],con: Connection,mandType:String,mandCode:String,mainMap:HashMap[ArtVarGeb, StoreQtyArticleEntity]): scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var hmResults = new scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity]
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {     
      val eksg_xd = getEksgId(params.puar.toInt,con)
     // val whereCluase = params.getBc2StocqueryString
     // val openOrdersStocBc2Articles = openOrdersStocArticlesQuery1 + whereCluase._1 + openOrdersStocArticlesQuery2 + whereCluase._2
      val openOrdersStocBc2Articles =storeStocBc2ArtQuery
      log.debug("Query for getBC2ArtEntitiesHasStoc:" + openOrdersStocBc2Articles)
      prst = con.prepareStatement(openOrdersStocBc2Articles)      
      prst.setInt(1, params.storeHierLfd.toInt)
      prst.setInt(2, eksg_xd)
      prst.setInt(3, params.storeHierLfd.toInt)
      prst.setInt(4, eksg_xd)
          
      log.info("Start  getBC2ArtEntitiesHasStoc ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.info("End  getBC2ArtEntitiesHasStoc ...  Call=>" + System.currentTimeMillis())
 
      while (rs.next()) {
        val projId = rs.getLong("projId")
        val projectArtId = rs.getLong("projectArtId")
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val gebiNr = rs.getInt("gebiNr")
        val dcNr = rs.getInt("dcNr")
       // val cutoffTime = rs.getInt("erste_zweite_lief_kz")
        val ord_Typ = rs.getString("ordTyp") 
        val sku = rs.getInt("SKU")
        val bcCode = rs.getInt("bccode")
        
        /* Prepare the article id, which will be used as unique key */
                val artID = new ArtVarGeb(artNr, varNr, gebiNr)
        hmResults.get(artID) match {
          case Some(art) => { /*if (cutoffTime == 1){
            if(art.flowType == "DSD") {art.ordNo1_=(rs.getLong("ordNr")); art.ordQty1_=(rs.getFloat("ordqty")); art.ordStatus1_=(rs.getString("ordstatus"))}
          }
          else if (cutoffTime == 2) {
            if(art.flowType == "DSD") {art.ordNo2_=(rs.getLong("ordNr")); art.ordQty2_=(rs.getFloat("ordqty")); art.ordStatus2_=(rs.getString("ordstatus"))}
          }*/ }
          case None => {
            if (artMD.contains(artID)) {
              var entity = StoreQtyArticleEntity(
                artMD.get(artID).get.artno, artMD.get(artID).get.varno, artMD.get(artID).get.gbno, artMD.get(artID).get.sgNr, artMD.get(artID).get.subSysNr, artMD.get(artID).get.articleDescription, artMD.get(artID).get.varDescription, dcNr, artMD.get(artID).get.projId //  :QC17509
                ,  artMD.get(artID).get.projektartikelId //:QC17509
              )
               entity.isFromNightRunNot_=(true)
              entity.flowType_=(artMD.get(artID).get.additionalArtInfo.assortType match { case 0 | 1 => "BBXD"; case 2 => "STAS"; case 3 => "BBXD_DSD"; case 4 => if ((ord_Typ != null) && (ord_Typ == "BBST")) "BBXD" else ord_Typ; case _ => "" })
              entity.merchGrp_=(artMD.get(artID).get.merchandiseGroup)
              
             /* if (cutoffTime == 1) { 
                if(entity.flowType == "DSD") {entity.ordNo1_=(rs.getLong("ordNr")); entity.ordQty1_=(rs.getFloat("ordqty")); entity.ordStatus1_=(rs.getString("ordstatus"))}
              } else if (cutoffTime == 2) {
                if(entity.flowType == "DSD") {entity.ordNo2_=(rs.getLong("ordNr")); entity.ordQty2_=(rs.getFloat("ordqty")); entity.ordStatus2_=(rs.getString("ordstatus"))}
              }*/
              
              entity.salesBdl_=(artMD.get(artID).get.additionalArtInfo.vkGebiNr)
              entity.setKgPiece_=(artMD.get(artID).get.kgpiece) //UFM-446
              entity.isFromNightRunNot_=(true)
              entity.skuBdl_=(sku)
              entity.setbcCode_=(bcCode)
             if(!mainMap.contains(artID)) hmResults += (artID -> entity)

            }
           
          }
        } // end of if
             
            }     
     
     if(!hmResults.isEmpty){
      if(mandType == "ASSCD") hmResults = getAsstcodes4NoNR(params,hmResults,con,mandCode)
      else if(mandType == "ACL") hmResults = getAclcodes4NoNR(params,hmResults,con,mandCode)
    //  hmResults= getSKU4NoNR(params,hmResults,con)
     }      
     hmResults
    }
     catch {
      case sqlE: SQLException => {
        log.error("getBC2ArtEntitiesHasStoc () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getBC2ArtEntitiesHasStoc() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
    } //end of try

    hmResults

  } //end of getBC2ArtEntitiesHasStoc   
     
      def getBC2ArtEntitiesHasOpenOrders(params: StoreQtySelectedFilterEntity, artMD: scala.collection.mutable.HashMap[ArtVarGeb, ArticleInfoEntity],con: Connection,mandType:String,mandCode:String,mainMap:HashMap[ArtVarGeb, StoreQtyArticleEntity]): scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity] = {
    var hmResults = new scala.collection.mutable.HashMap[ArtVarGeb, StoreQtyArticleEntity]
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {     
      val eksg_xd = getEksgId(params.puar.toInt,con)
     // val whereCluase = params.getBc2OpenOrdersqueryString
      //val openOrdersStocBc2Articles = openOrdersStocArticlesQuery1 + whereCluase._1+ openOrdersStocArticlesQuery2 + whereCluase._2
      val openOrdersStocBc2Articles = openOrdersBC2ArtQuery
      log.debug("Query for getBC2ArtEntitiesHasOpenOrders:" + openOrdersStocBc2Articles)
      prst = con.prepareStatement(openOrdersStocBc2Articles)      
      prst.setInt(1, params.storeHierLfd.toInt)
      prst.setInt(2, eksg_xd)
      prst.setInt(3, params.storeHierLfd.toInt)
      prst.setInt(4, eksg_xd)
          
      log.info("Start  getBC2ArtEntitiesHasOpenOrders ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.info("End  getBC2ArtEntitiesHasOpenOrders ...  Call=>" + System.currentTimeMillis())
 
      while (rs.next()) {
        val projId = rs.getLong("projId")
        val projectArtId = rs.getLong("projectArtId")
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val gebiNr = rs.getInt("gebiNr")
        val dcNr = rs.getInt("dcNr")
       // val cutoffTime = rs.getInt("erste_zweite_lief_kz")
        val ord_Typ = rs.getString("ordTyp") 
        val sku = rs.getInt("SKU")
        val bcCode = rs.getInt("bccode")
        
        /* Prepare the article id, which will be used as unique key */
                val artID = new ArtVarGeb(artNr, varNr, gebiNr)
        hmResults.get(artID) match {
          case Some(art) => { /*if (cutoffTime == 1){
            if(art.flowType == "DSD") {art.ordNo1_=(rs.getLong("ordNr")); art.ordQty1_=(rs.getFloat("ordqty")); art.ordStatus1_=(rs.getString("ordstatus"))}
          }
          else if (cutoffTime == 2) {
            if(art.flowType == "DSD") {art.ordNo2_=(rs.getLong("ordNr")); art.ordQty2_=(rs.getFloat("ordqty")); art.ordStatus2_=(rs.getString("ordstatus"))}
          }*/ }
          case None => {
            if (artMD.contains(artID)) {
              var entity = StoreQtyArticleEntity(
                artMD.get(artID).get.artno, artMD.get(artID).get.varno, artMD.get(artID).get.gbno, artMD.get(artID).get.sgNr, artMD.get(artID).get.subSysNr, artMD.get(artID).get.articleDescription, artMD.get(artID).get.varDescription, dcNr, artMD.get(artID).get.projId //  :QC17509
                ,  artMD.get(artID).get.projektartikelId //:QC17509
              )
               entity.isFromNightRunNot_=(true)
              entity.flowType_=(artMD.get(artID).get.additionalArtInfo.assortType match { case 0 | 1 => "BBXD"; case 2 => "STAS"; case 3 => "BBXD_DSD"; case 4 => if ((ord_Typ != null) && (ord_Typ == "BBST")) "BBXD" else ord_Typ; case _ => "" })
              entity.merchGrp_=(artMD.get(artID).get.merchandiseGroup)
              
             /* if (cutoffTime == 1) { 
                if(entity.flowType == "DSD") {entity.ordNo1_=(rs.getLong("ordNr")); entity.ordQty1_=(rs.getFloat("ordqty")); entity.ordStatus1_=(rs.getString("ordstatus"))}
              } else if (cutoffTime == 2) {
                if(entity.flowType == "DSD") {entity.ordNo2_=(rs.getLong("ordNr")); entity.ordQty2_=(rs.getFloat("ordqty")); entity.ordStatus2_=(rs.getString("ordstatus"))}
              }*/
              
              entity.salesBdl_=(artMD.get(artID).get.additionalArtInfo.vkGebiNr)
              entity.setKgPiece_=(artMD.get(artID).get.kgpiece) //UFM-446
              entity.isFromNightRunNot_=(true)
              entity.skuBdl_=(sku)
              entity.setbcCode_=(bcCode)
            if(!mainMap.contains(artID))  hmResults += (artID -> entity)
              

            }
          }
        } // end of if
      }     
      
     if(!hmResults.isEmpty){
      if(mandType == "ASSCD") hmResults = getAsstcodes4NoNR(params,hmResults,con,mandCode)
      else if(mandType == "ACL") hmResults = getAclcodes4NoNR(params,hmResults,con,mandCode)
         //hmResults= getSKU4NoNR(params,hmResults,con)
     }      
     hmResults
    }
     catch {
      case sqlE: SQLException => {
        log.error("getBC2ArtEntitiesHasOpenOrders () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getBC2ArtEntitiesHasOpenOrders() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
    } //end of try

    hmResults

  } //end of getBC2ArtEntitiesHasOpenOrders   
      
      
      def additionalArtInfoForNotInMemory(artEntity:StoreQtyArticleEntity, params: StoreQtySelectedFilterEntity,con:Connection) ={
          var prst: PreparedStatement = null
          var prstIns: PreparedStatement = null
          var rs: ResultSet = null
        
         try {
          prst = con.prepareStatement(artInfoQry.toString())
          prst.setInt(1, RootApp.vl_HierLfd)
          prst.setInt(2, artEntity.artNr)
          prst.setInt(3, artEntity.varNr)
          prst.setInt(4, artEntity.gebiNr)
          prst.setDate(5, DateUtil.toSqlDate(params.ordDay))
          prst.setDate(6, DateUtil.toSqlDate(params.ordDay))
          prst.setDate(7, DateUtil.toSqlDate(params.ordDay))
          val rs = prst.executeQuery()
          while (rs.next){
            artEntity.artDesc = (rs.getString("artDesc"))
            artEntity.varDesc = (rs.getString("varDesc"))
            artEntity.merchGrp_= (rs.getString("mercGrp"))
            artEntity.subSysNr= rs.getInt("subsys")
           
          } // end of while loop
          if (rs != null) rs.close()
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
      }
      
      
       def checkOpenOrdersForProc7artForMovie(params: StoreQtySelectedFilterEntity,eleArt:StoreQtyArticleEntity,con: Connection): Boolean = {
    var prst: PreparedStatement = null
   
    var rs: ResultSet = null
    var openOrdersExists =false
    try {     
      val eksg_xd = getEksgId(params.puar.toInt,con)
      val openOrdersForProc7art = openOrdersforProc7ArticleForMovie1  + openOrdersforProc7ArticleForMovie2
      log.debug("Query for checkOpenOrdersForProc7art:" + openOrdersForProc7art)
      prst = con.prepareStatement(openOrdersForProc7art)  
     prst.setInt(1, params.storeHierLfd.toInt)
      prst.setInt(2, eksg_xd)
      prst.setInt(3, eleArt.artNr)
      prst.setInt(4, eleArt.varNr)
      prst.setInt(5, eleArt.gebiNr)
      prst.setInt(6, params.storeHierLfd.toInt)
      prst.setInt(7, eksg_xd)
      prst.setInt(8, eleArt.artNr)
      prst.setInt(9, eleArt.varNr)
      prst.setInt(10, eleArt.gebiNr)
      prst.setInt(11, params.storeHierLfd.toInt)
      prst.setInt(12, eksg_xd)
      prst.setInt(13, eleArt.artNr)
      prst.setInt(14, eleArt.varNr)
      prst.setInt(15, eleArt.gebiNr)
          
      log.debug("Start  checkOpenOrdersForProc7artForMovie ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.debug("End  checkOpenOrdersForProc7artForMovie ...  Call=>" + System.currentTimeMillis())
 
      while (rs.next()) {
        openOrdersExists = true
     }     
    }
     catch {
      case sqlE: SQLException => {
        log.error("checkOpenOrdersForProc7artForMovie () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("checkOpenOrdersForProc7artForMovie() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      
    } //end of try

    openOrdersExists

  } //end of checkOpenOrdersForProc7artForMovie 
      
       def checkOpenOrdersForProc7art(params: StoreQtySelectedFilterEntity,eleArt:StoreQtyArticleEntity,con: Connection): Boolean = {
    var prst: PreparedStatement = null
   
    var rs: ResultSet = null
    var salesorStockExists =false
    try {     
      val eksg_xd = getEksgId(params.puar.toInt,con)
      val queryString = params.getproc7queryString()
      val stocOpenOrdersForProc7art = openOrdersStocArticlesQuery1 + queryString._1 + openOrdersStocArticlesQuery2 + queryString._2
      log.debug("Query for checkOpenOrdersForProc7art:" + stocOpenOrdersForProc7art)
      prst = con.prepareStatement(stocOpenOrdersForProc7art)  
      prst.setInt(1, eleArt.artNr)
      prst.setInt(2, eleArt.varNr)
      prst.setInt(3, eleArt.gebiNr)
      prst.setInt(4, params.storeHierLfd.toInt)
      prst.setInt(5, eksg_xd)
      prst.setInt(6, params.storeHierLfd.toInt)
      prst.setInt(7, eksg_xd)
      prst.setInt(8, eleArt.artNr)
      prst.setInt(9, eleArt.varNr)
      prst.setInt(10, eleArt.gebiNr)
          
      log.info("Start  checkOpenOrdersForProc7art ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.info("End  checkOpenOrdersForProc7art ...  Call=>" + System.currentTimeMillis())
 
      while (rs.next()) {
        salesorStockExists = true
     }     
    }
     catch {
      case sqlE: SQLException => {
        log.error("checkOpenOrdersForProc7art () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("checkOpenOrdersForProc7art() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      
    } //end of try

    salesorStockExists

  } //end of checkStocOpenOrdersForProc7art 
       
   
       def checkStocForProc7art(params: StoreQtySelectedFilterEntity,eleArt:StoreQtyArticleEntity,con: Connection): Boolean = {
    var prst: PreparedStatement = null
   
    var rs: ResultSet = null
    var isStockExists =false
    try {     
      val eksg_xd = getEksgId(params.puar.toInt,con)
      val stocOpenOrdersForProc7art = openOrdersStocArticlesQuery1 + " and (c.menge_stk>0) and b.art_nr=?   and b.var=?    and b.gebi_nr=? " + openOrdersStocArticlesQuery2 + "and (c.menge_stk>0) and oa.art_nr=?   and oa.var=?   and oa.gebi_nr=?" 
      log.debug("Query for checkStocForProc7art:" + stocOpenOrdersForProc7art)
      prst = con.prepareStatement(stocOpenOrdersForProc7art)  
      prst.setInt(1, eleArt.artNr)
      prst.setInt(2, eleArt.varNr)
      prst.setInt(3, eleArt.gebiNr)
      prst.setInt(4, params.storeHierLfd.toInt)
      prst.setInt(5, eksg_xd)
      prst.setInt(6, params.storeHierLfd.toInt)
      prst.setInt(7, eksg_xd)
      prst.setInt(8, eleArt.artNr)
      prst.setInt(9, eleArt.varNr)
      prst.setInt(10, eleArt.gebiNr)
          
      log.info("Start  checkStocForProc7art ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.info("End  checkStocForProc7art ...  Call=>" + System.currentTimeMillis())
 
      while (rs.next()) {
        isStockExists = true
     }     
    }
     catch {
      case sqlE: SQLException => {
        log.error("checkStocForProc7art () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("checkStocForProc7art() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      
    } //end of try

    isStockExists

  } //end of checkStocForProc7art      
       
       
  /**
   * To set DSD details for DSD articles.
   */

  def setDSDDetails(artList: HashMap[ArtVarGeb, StoreQtyArticleEntity], OrdDay: java.util.Date, sid: Int, con: Connection) = {
    var rs: java.sql.ResultSet = null
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(orderQuery)
      pStmt.setDate(1, DateUtil.toSqlDate(OrdDay))
      pStmt.setInt(2, sid)
      log.debug("Start  executing setDSDDetails...Call=>" + System.currentTimeMillis())
      rs = pStmt.executeQuery()
      log.debug("End  executing setDSDDetails ...Call=>" + System.currentTimeMillis())
      while (rs.next()) {
        val artNr = rs.getInt("art_nr")
        val varNr = rs.getInt("var")
        val gebiNr = rs.getInt("gebi_nr")
        artList.contains(ArtVarGeb(artNr, varNr, gebiNr)) match {
          case true => {
            val artEnty = artList.get(ArtVarGeb(artNr, varNr, gebiNr)).get;
            if (rs.getInt("cot") == 1) { artEnty.ordNo1_=(rs.getLong("ORDNO")); artEnty.ordQty1_=(rs.getFloat("ordQty")); artEnty.ordStatus1_=(rs.getString("ordstatus")) }
            else if (rs.getInt("cot") == 2) { artEnty.ordNo2_=(rs.getLong("ORDNO")); artEnty.ordQty2_=(rs.getFloat("ordQty")); artEnty.ordStatus2_=(rs.getString("ordstatus")) }
          }
          case _ =>
          /** nothing to do*/
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("setDSDDetails() falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("setDSDDetails() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()

    }

  } //end of setDSDDetails

  /**
   * To get the complete Query for transaction tables based on filter criteria.
   */
  def getSQArtQry(filter: StoreQtySelectedFilterEntity): String = {
    val resultQuery = (sqArtQry.toString()) // + filter.getWhereClause()) 
    resultQuery
  } //end of getSQArtQry

  /**
   * To get the HIERLFD and salesLineNr
   */
  def getHierLfdAndSaleLineNr(con: Connection, pStmt: PreparedStatement, params: StoreQtySelectedFilterEntity): ListBuffer[Int] = {
    var rs: java.sql.ResultSet = null
    var liResult = new ListBuffer[Int]()
    try {
	  pStmt.setDate(1, DateUtil.toSqlDate(params.ordDay))
      rs = pStmt.executeQuery()
      while (rs.next()) {
        liResult.append(rs.getInt("hierLfd"))
        liResult.append(rs.getInt("salesLineNr"))
      } //end of while
    } catch {
      case e: Exception =>
        log.error("", e)
        throw e
    } finally {
      if (rs != null) rs.close()
    }
    liResult
  } // end of getHierLfdAndSaleLineNr

  /* The method is to log the prepared stock order entities information 
	* Call this method to log complete entity information for debug 
	*/
  def debugInfo(hmSQArtEntities: HashMap[ArtVarGeb, StoreQtyArticleEntity]) = {
    hmSQArtEntities.foreach(artEnt => {
      log.debug("==================Start Debug Information=======================================")
      log.debug("Artikel Entity:-" + " art_nr:" + artEnt._2.artNr + " var:" + artEnt._2.varNr + " gebi_nr:" + artEnt._2.gebiNr + " subSysNr:" + artEnt._2.subSysNr)
      log.debug(" artEnt._2.dcName:" + artEnt._2.dcName + " artEnt._2.dcmoq:" + artEnt._2.dcmoq + " artEnt._2.dcFactor:" + artEnt._2.dcFactor + " artEnt._2.dcNr:" + artEnt._2.dcNr)
      log.debug(" artEnt._2.isSplitAllowed:" + artEnt._2.isSplitAllowed + " artEnt._2.maxSplitAtArtLevel:" + artEnt._2.maxSplitAtArtLevel)
      log.debug(" artEnt._2.isPromotionActive:" + artEnt._2.isPromotionActive)
      log.debug(" artEnt._2.comments:" + artEnt._2.comments)
      log.debug(" artEnt._2.todayQty:" + artEnt._2.todayQty + " artEnt._2.futureQty:" + artEnt._2.futureQty)
      log.debug(" artEnt._2.ordStatus1: " + artEnt._2.ordStatus1)
      log.debug(" artEnt._2.ordStatus1: " + artEnt._2.ordStatus2)
      log.debug(" artEnt._2.merchandiseGroup: " + artEnt._2.merchGrp)
      log.debug(" artEnt._2.delDay1: " + artEnt._2.delDay1)
      log.debug(" artEnt._2.delDay2: " + artEnt._2.delDay2)
      log.debug(" artEnt._2.buyingBdlQty: " + artEnt._2.buyingBdlQty)
      log.debug(" artEnt._2.margin: " + artEnt._2.margin)
      log.debug(" artEnt._2.ekBuyPriceToday: " + artEnt._2.ekBuyPriceToday)

      log.debug("\n\t\t splitEnty1.qty1:" + artEnt._2.splitEnty1.qty1 + " splitEnty1.qty2:" + artEnt._2.splitEnty1.qty2)
      log.debug(" splitEnty1.qty3:" + artEnt._2.splitEnty1.qty3 + "  splitEnty1.qty4:" + artEnt._2.splitEnty1.qty4)

      log.debug("\n\t\t\t splitEnty2.qty1:" + artEnt._2.splitEnty2.qty1 + " splitEnty2.qty2:" + artEnt._2.splitEnty2.qty2)
      log.debug(" splitEnty2.qty3:" + artEnt._2.splitEnty2.qty3 + "  splitEnty2.qty4:" + artEnt._2.splitEnty2.qty4)

      log.debug("\n\t\t\t splitEnty1.pos1:" + artEnt._2.splitEnty1.pos1 + " splitEnty1.pos2:" + artEnt._2.splitEnty1.pos2)
      log.debug(" splitEnty1.pos3:" + artEnt._2.splitEnty1.pos3 + "  splitEnty1.pos4:" + artEnt._2.splitEnty1.pos4)

      log.debug("\n\t\t\t splitEnty2.pos1:" + artEnt._2.splitEnty2.pos1 + " splitEnty2.pos2:" + artEnt._2.splitEnty2.pos2)
      log.debug("splitEnty2.pos3:" + artEnt._2.splitEnty2.pos3 + "  splitEnty2.pos4:" + artEnt._2.splitEnty2.pos4)

      log.debug("=====================End Debug Information=======================================")
    })
  } //end of debugInfo
  
    
   /*18.2.000 Article Blocking in Store Quantity screen */
  def doSaveCheckdArtList(checkdArtList: ListBuffer[StoreQtyArticleEntity], filter: StoreQtySelectedFilterEntity): Int = {
    var result = 0
    val con = RootApp.datasource.getConnection()
    var pstmtIns: PreparedStatement = null
    var pstmtDel: PreparedStatement = null
    try {
      /* To maintain the save/delete operation of a save in a single transaction */
      con.setAutoCommit(false);
      pstmtIns = con.prepareStatement(saveBlockdArtQuery)
      pstmtDel = con.prepareStatement(delArtQry)
      var insertCheckList = checkdArtList.filterNot(_.blockArt)
      var deleteCheckList = checkdArtList.filter((_.blockArt))
      log.debug(" saveBlockdArtQuery=> " + saveBlockdArtQuery)
      insertCheckList.foreach(ele => {
        pstmtIns.setInt(1, ele.artNr)
        pstmtIns.setInt(2, ele.varNr)
        pstmtIns.setInt(3, ele.gebiNr)
        pstmtIns.setInt(4, filter.storeHierLfd.toInt)
        //pstmtIns.setInt(5, ele.dcNr)
        //pstmtIns.setString(6, ele.flowType)//Assortment Type
        pstmtIns.setString(5, filter.loggedInUserID)//Blocked user
        pstmtIns.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date())) //Blocked date
        pstmtIns.setString(7, filter.loggedInUserID) //modified user
        pstmtIns.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
        pstmtIns.addBatch()
      }) // end of blocked article loop
      pstmtIns.executeBatch()
      
      log.debug(" delArtQry=> " + delArtQry)
      deleteCheckList.foreach(ele => {
        pstmtDel.setInt(1, ele.artNr)
        pstmtDel.setInt(2, ele.varNr)
        pstmtDel.setInt(3, ele.gebiNr)
        pstmtDel.setInt(4, filter.storeHierLfd.toInt)
        //pstmtDel.setInt(5, ele.dcNr)
        pstmtDel.addBatch()
      }) // end of Unblock article loop
      pstmtDel.executeBatch()
      
      /* Commit the total transaction */
       con.commit()
     log.debug(" article blocking/unblocking successfully done ... for  Article(s): " + checkdArtList.map(_.artNr))
    } catch {
      case sqlE: SQLException => {
        log.error("doSaveCheckdList() SQL operation is failed:", sqlE)
        result = -1
      }
      case e: Throwable => {
        log.error("doSaveCheckdList() operation is failed:", e)
        result = -1
      }
    } finally {
      /** do finally operations */
      if (con != null) con.close()
      if (pstmtIns != null) pstmtIns.close()
      if (pstmtDel != null) pstmtDel.close()
    } //end of try

    result
  } //end of doSaveCheckdList


  /**
   * To do the data sync operation of a given list of articles
   */
  def doSync(lbSQArtEntities: ListBuffer[StoreQtyArticleEntity], filter: StoreQtySelectedFilterEntity): Int = {
    var retResult = 0
    var con: Connection = null
    val dateFormat = DateUtil.dateFormat
    var lbAdd = new ListBuffer[StoreQtyArticleEntity]
    var lbUpd = new ListBuffer[StoreQtyArticleEntity]
    var dsdlbAdd = new ListBuffer[StoreQtyArticleEntity]
    var dsdlbUpd = new ListBuffer[StoreQtyArticleEntity]
    val crudGlue = new DSDOrdInsUpdGlue()
    try {
      log.info("  USER [ " + filter.loggedInUserID + " ]  STORE  [" + filter.sid + "]  Start: doSync() "); val startTime = DateUtil.getLogTime
      /*Get DB connection*/
      con = RootApp.datasource.getConnection()

      /* To maintain the sync operation of a save in a single transaction */
      con.setAutoCommit(false);
      /*
       * Looping each  article and checking for the INSERT/UPDATE Operation
       */
      lbSQArtEntities.groupBy(_.projetId).foreach(ele => {
        lbAdd.clear(); lbUpd.clear()
        lbAdd.++=(ele._2.filter(_.changeType == StateChangeType.ADD))
        lbUpd.++=(ele._2.filter(_.changeType == StateChangeType.UPDATE))

        /* val changeType = eleArt.getChangeType
               
               changeType match {
                case StateChangeType.ADD => {
                  
                  lbAdd.append(eleArt)
                  
                } // end of ADD 
                case StateChangeType.UPDATE => {
                  lbUpd.append(eleArt)
                  
                }// end of UPDATE
                
                case _ => {}  
               } // end of match 
*/

        if (lbAdd.size > 0) {
          val dsdlbAdd = dsdArtFunc(lbAdd)
           if (dsdlbAdd.size > 0)
          crudGlue.updateDsdOrderRecords4DSD(dsdlbAdd, filter.loggedInUserID, con)
          lbAdd = lbAdd.filterNot(_.flowType == RootAppConstants.DSD_TYP)
          if (lbAdd.size > 0)
            retResult = sqInsUpdGlue.insertOrUpdateHeaderTabRecord(lbAdd, filter, con)
        }
        if (lbUpd.size > 0) {
          val dsdlbUpd = dsdArtFunc(lbUpd)
          if (dsdlbUpd.size > 0)
          crudGlue.updateDsdOrderRecords4DSD(dsdlbUpd, filter.loggedInUserID, con)
          lbUpd = lbUpd.filterNot(_.flowType == RootAppConstants.DSD_TYP)
          if (lbUpd.size > 0)
            retResult = sqInsUpdGlue.insertOrUpdateHeaderTabRecord(lbUpd, filter, con)
        }
      }) // end of 

      /* Commit the total transaction */
      con.commit()
      log.info(" USER [ " + filter.loggedInUserID + " ] STORE [" + filter.sid + "] No.of Articles saved/updated: lbAdd.size->[" 
          + lbAdd.size + "]: dsdlbAdd.size->[" + dsdlbAdd.size + "]: lbUpd.size ->[" 
          + lbUpd.size  + "]: dsdlbUpd.size ->[" + dsdlbUpd.size  + "]")

      log.info("  USER [ " + filter.loggedInUserID + " ]  STORE  [" + filter.sid + "]   End: doSync():  method duration " + DateUtil.getLogDuration(startTime))
    } catch {
      case e: Exception => {
        retResult = -1
        log.error("Data sync operation of Articles is failed:", e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try
    retResult
  } //end of doSync 
  //transform entity function 
  val dsdArtFunc = (liSQEnty: ListBuffer[StoreQtyArticleEntity]) => liSQEnty.filter(_.flowType == RootAppConstants.DSD_TYP).flatMap(dsdArtKey(_)) //.toSeq.filter(mapEle => mapEle._2.filter(_.ordType != "DSD").size > 0)
  val dsdArtKey = (sqEnty: StoreQtyArticleEntity) => {
    val entityLst = ListBuffer[DSDOrdEntity]()
    if (sqEnty.delDay1 != null) {
      entityLst.+=(DSDOrdEntity(sqEnty.artNr, sqEnty.artDesc, sqEnty.varNr, sqEnty.gebiNr,
        sqEnty.subSysNr, 1, sqEnty.vkSellPrice, sqEnty.ordQty1, sqEnty.projetArticleId.toInt,
        sqEnty.ordNo1, "NEW", 0, false, 0.0f))
    }
    if (sqEnty.delDay2 != null) {
      entityLst.+=(DSDOrdEntity(sqEnty.artNr, sqEnty.artDesc, sqEnty.varNr, sqEnty.gebiNr,
        sqEnty.subSysNr, 1, sqEnty.vkSellPrice, sqEnty.ordQty2, sqEnty.projetArticleId.toInt,
        sqEnty.ordNo2, "NEW", 0, false, 0.0f))
    }
    entityLst
  } // end of transform entity function

  /**Getting all UFO attributes data and set the values to articles List*/
  def setSGInfoData(artList: HashMap[ArtVarGeb, StoreQtyArticleEntity], promoArtList: ListBuffer[ArticlePromotionEntity], selFLEnty: StoreQtySelectedFilterEntity, hmFilterdArtMD: HashMap[ArtVarGeb, ArticleInfoEntity], con: Connection, isFromRefresh: Boolean = false) = {
    var sgEntityMap = HashMap[Int, SQSGSalesInfoEntity]()
    val supNameMap = HashMap[String, String]()
    try {
      
      val eksgId = getEksgId(selFLEnty.puar.toInt, con)
      log.info("Start getSgArticleInfo4ArtList ...Call=> " + System.currentTimeMillis())
      if (!isFromRefresh) ufoAttrInfoList = getSgArticleInfo4ArtList(selFLEnty, eksgId,promoArtList,con)
      log.info("End getSgArticleInfo4ArtList ...Call=> " + System.currentTimeMillis())
      log.info("Start getOpenOrdersList ...Call=> " + System.currentTimeMillis())
      val openOrdList = getOpenOrdersList(selFLEnty, eksgId, con, hmFilterdArtMD)
      log.info("End getOpenOrdersList ...Call=> " + System.currentTimeMillis())
      log.info("Start getArtListPromoInfo ...Call=> " + System.currentTimeMillis())
      //val promoArtList = new PromotionInfoGlue().getArtListPromoInfo(DateUtil.today, null, false, con, stHierLfd = selFLEnty.storeHierLfd.toInt, isReq14DaysPromo = true, isOnlySqArt = true)
      log.info("End getArtListPromoInfo ...Call=> " + System.currentTimeMillis())
      sgEntityMap = setInfotoSalesList(ufoAttrInfoList, hmFilterdArtMD)
      setAdlInfotoOpenOrdList(openOrdList, hmFilterdArtMD, promoArtList,artList)
      val SgNrList = sgEntityMap.keySet
      val StockSum = getsgStockTot(selFLEnty.ordDay,SgNrList.toList,selFLEnty.puar.toInt,selFLEnty.storeHierLfd.toInt)
      /*Preparing SG entity map by setting open orders List**/
      //sgEntityMap.map(ele => ele._2.openOrdersList = openOrdList.filter(_.sgNr == ele._1).groupBy(_.avg))
      openOrdList.groupBy(_.sgNr).foreach(ele =>
        if (sgEntityMap.contains(ele._1)) sgEntityMap.get(ele._1).get.openOrdersList = ele._2.groupBy(_.avg)
        else {
          val sgEntity = SQSGSalesInfoEntity()
          sgEntity.sgNr = ele._1
          sgEntity.openOrdersList = ele._2.groupBy(_.avg)
          sgEntityMap.+=(ele._1 -> sgEntity)
        })

      /*Setting the UFO info to articles List**/
      /*      artList.foreach(artEntity => {
        if (ufoAttrInfoList.contains(artEntity._1)) {
          val ele = ufoAttrInfoList.get(artEntity._1).get
          artEntity._2.salesInfoList = ele._1
          artEntity._2.moveHistoryEntity = ele._2
          artEntity._2.adlInfoEntity = ele._3
          
          if (artEntity._2.adlInfoEntity.suppNr != null && artEntity._2.adlInfoEntity.suppNr.size >0 ) {
            artEntity._2.commSupp=artEntity._2.adlInfoEntity.suppNr
            val singleSupplier = artEntity._2.adlInfoEntity.suppNr.split(",").head
            artEntity._2.adlInfoEntity.suppNr = singleSupplier
            val supNameKey = supNameMap.get(singleSupplier)
            supNameKey match {
              case Some(x) => artEntity._2.adlInfoEntity.suppName_=(supNameKey.get)
              case _       => artEntity._2.adlInfoEntity.suppName_=(getSuppName(artEntity._2.adlInfoEntity.suppNr, con))
            }
            supNameMap.+=(artEntity._2.adlInfoEntity.suppNr -> artEntity._2.adlInfoEntity.suppName)

          }
        }*/
      artList.foreach(artEntity => {
        if (ufoAttrInfoList.contains(artEntity._1)) {
          val ele = ufoAttrInfoList.get(artEntity._1).get
          artEntity._2.salesInfoList = ele._1
          artEntity._2.moveHistoryEntity = ele._2
          artEntity._2.adlInfoEntity = ele._3
          StockSum.foreach(elem=>{
            if(elem._1!=0){
            if(elem._1 == ele._2.sgNr){
              artEntity._2.moveHistoryEntity.stock_=(elem._2)
            }
            }
          })
          
          //if(!isMovieEnable) hmSQrdInf.get(artID).get.storeStock_=(openStock)
          // ufm-843 change start of the day stock is fteching for markt sales table
          artEntity._2.storeOpenStock_=(ele._3.menge_stk)
         if(!isMovieEnable)artEntity._2.storeStock_=(ele._3.menge_stk)
          if (artEntity._2.adlInfoEntity.suppNr != null && artEntity._2.adlInfoEntity.suppNr.size > 0) {
            artEntity._2.commSupp = artEntity._2.adlInfoEntity.suppNr
            val singleSupplier = artEntity._2.adlInfoEntity.suppNr.split(",").head
            artEntity._2.adlInfoEntity.suppNr = singleSupplier
            val supNameKey = supNameMap.get(singleSupplier)
            supNameKey match {
              case Some(x) => artEntity._2.adlInfoEntity.suppName_=(supNameKey.get)
              case _       => artEntity._2.adlInfoEntity.suppName_=(getSuppName(artEntity._2.adlInfoEntity.suppNr, con, selFLEnty))
            }
            supNameMap.+=(artEntity._2.adlInfoEntity.suppNr -> artEntity._2.adlInfoEntity.suppName)

          }
        }
        /**Setting the promo info to the articles List*/
        artEntity._2.promoList = promoArtList.filter(_.avg == artEntity._2.avg)
        /** Setting the today and future open orders qty to article entity.*/
        val openOrdArtEntites = openOrdList.filter(_.avg == artEntity._2.avg)
        if (!openOrdArtEntites.isEmpty) {
          artEntity._2.todayQty_=(openOrdArtEntites.filter(_.deliveryDate == today).foldLeft(0f)(_ + _.OrdQty))
          artEntity._2.futureQty_=(openOrdArtEntites.filter(ele => DateUtil.isFutureDate(ele.deliveryDate)).foldLeft(0f)(_ + _.OrdQty))
        }
      })

    } catch {
      case sqlEx: SQLException => log.error("getSGInfoData failed", sqlEx)
      case ex: Exception       => log.error("getSGInfoData failed", ex)
    }
    sgEntityMap
  }
  //To get total Sum of Stock
 def getsgStockTot(ordDay:Date,sgNr:List[Int],puar:Int,hierLfd:Int) = {
   val sgEntityMap = HashMap[Int, Int]()
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result = 0
    try {
      val sgNrs = if(sgNr.isEmpty) "null" else sgNr.mkString(",")
      pstmt = con.prepareStatement(getsgStockTotQuery(sgNrs))
      pstmt.setDate(1,DateUtil.toSqlDate(ordDay))
      pstmt.setInt(2,puar)
      pstmt.setInt(3,hierLfd)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        //val sgNr = rs.getInt(1)
        //val totalStock = rs.getInt(2)
         //val result = (sgNr,totalStock)
        sgEntityMap.+= (rs.getInt("sg") -> rs.getInt("stock"))
      }
      if(rs !=null) rs.close()
    }catch {
      case sqlE: SQLException => {
        log.error("getsgStockTot() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getsgStockTot() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    sgEntityMap

  } // end of getsgStockTot

 //To update sellout with markdownstock in zb_t_markt_sales
 def doUpdateMarkDown(promoArtList: ListBuffer[SelloutDetailsEntity]) = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result = 0
    try {
      if(promoArtList!=null){
      pstmt = con.prepareStatement(updateMarkdownQuery)
      promoArtList.foreach(ele=>{
      pstmt.setFloat(1,ele.markDownStock)
      pstmt.setInt(2,ele.articleNo)
      pstmt.setInt(3,ele.variant)
      pstmt.setInt(4,ele.ekbundleNo)
      pstmt.setInt(5,ele.locationId)
      pstmt.executeUpdate()
      })
      }
    }catch {
      case sqlE: SQLException => {
        log.error("doUpdateMarkDown() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("doUpdateMarkDown() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }

  } // end of doUpdateMarkDown
 
 //To update sellout with markdownstock in zb_t_markt_sales
 def doUpdateMarkDownSales(promoArtList: ListBuffer[SelloutDetailsEntity]) = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result = 0
    try {
      if(promoArtList!=null){
      pstmt = con.prepareStatement(updateMarkdownSalesQuery)
      promoArtList.foreach(ele=>{
      pstmt.setFloat(1,ele.markDownStockSales)
      pstmt.setInt(2,ele.articleNo)
      pstmt.setInt(3,ele.variant)
      pstmt.setInt(4,ele.ekbundleNo)
      pstmt.setInt(5,ele.locationId)
      pstmt.executeUpdate()
      })
      }
    }catch {
      case sqlE: SQLException => {
        log.error("doUpdateMarkDownSales() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("doUpdateMarkDownSales() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }

  } // end of doUpdateMarkDown
 
  def getBKZ(sid:Int):Int=
 {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var hier_lfd=0
    try {
      pStmt = con.prepareStatement(qryforHierlfd)
      pStmt.setInt(1,sid)
      rs = pStmt.executeQuery()
      
      while (rs.next()) {
             
                 hier_lfd = rs.getInt("BKZ")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getBKZ:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getBKZ:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
          
    hier_lfd
 }
 
   
 
  /* Setting additional information for open order entites**/
  def setAdlInfotoOpenOrdList(openOrdList: ListBuffer[SQOpenOrderArticleEntity], hmFilterdArtMD: HashMap[ArtVarGeb, ArticleInfoEntity], promoArtList: ListBuffer[ArticlePromotionEntity],artList: HashMap[ArtVarGeb, StoreQtyArticleEntity]) = {
    var promoEntity4DelDay = ListBuffer[ArticlePromotionEntity]()
    openOrdList.foreach(ele => {
      if (hmFilterdArtMD.contains(ele.avg)) {
        val artEnty = hmFilterdArtMD.get(ele.avg).get
        ele.artDesc = artEnty.articleDescription
        ele.varDesc = artEnty.varDescription
        ele.subSysNr = artEnty.subSysNr
      }
      else{
        if (artList.contains(ele.avg)) {
          val artEnty = artList.get(ele.avg).get
        ele.artDesc = artEnty.artDesc
        ele.varDesc = artEnty.varDesc
        ele.subSysNr = artEnty.subSysNr
        ele.sgNr =artEnty.sortGrpNr
          
        }
      }

      if (!promoArtList.isEmpty) promoEntity4DelDay = promoArtList.filter(promoEntity => (promoEntity.avg == ele.avg && (ele.deliveryDate.compareTo(promoEntity.validFrom) >= 0 && ele.deliveryDate.compareTo(promoEntity.validTo) <= 0)))
      ele.promoId = if (!promoEntity4DelDay.isEmpty) promoEntity4DelDay.head.promotionId else 0

    })
  }
  /* Setting additional information for sales entites**/
  def setInfotoSalesList(salesInfoList: HashMap[ArtVarGeb, (ListBuffer[SQSalesInfoEntity], SQMoveHistoryEntity, SQAdlOrderInfoEntity)], hmFilterdArtMD: HashMap[ArtVarGeb, ArticleInfoEntity]) = {
    val sgEntityMap = HashMap[Int, SQSGSalesInfoEntity]()
    val salesInfoMapBysgNr = salesInfoList.flatMap(_._2._1).groupBy(_.sgNr)
    /*Preparing SG entity map by setting Sales History List**/
    salesInfoMapBysgNr.foreach(ele => {
      val sgEntity = SQSGSalesInfoEntity()
      val salesHistoryList = HashMap[ArtVarGeb, ListBuffer[SQSalesInfoEntity]]()
      sgEntity.sgNr = ele._1
      /*Setting the article description to sales entites*/
      ele._2.groupBy(_.avg).foreach(avgMap => {
        if (hmFilterdArtMD.contains(avgMap._1)) {
          val artEnty = hmFilterdArtMD.get(avgMap._1).get
          avgMap._2.foreach(salesEntity => { salesEntity.artDesc = artEnty.articleDescription; salesEntity.varDesc = artEnty.varDescription; salesEntity.subSysNr = artEnty.subSysNr })
        }
      })
      ele._2.groupBy(_.avg).map(ele => salesHistoryList.+=((ele._1 -> ListBuffer().++=(ele._2))))

      sgEntity.salesHistoryList = salesHistoryList
      sgEntityMap.+=(ele._1 -> sgEntity)
    })
    sgEntityMap
  }

  /**Getting the UFO attributes data from Master tables*/
  def getSgArticleInfo4ArtList(selFLEnty: StoreQtySelectedFilterEntity, eksgId: Int,promoArtList: ListBuffer[ArticlePromotionEntity], con: Connection): HashMap[ArtVarGeb, (ListBuffer[SQSalesInfoEntity], SQMoveHistoryEntity, SQAdlOrderInfoEntity)] = {
    var prstt: PreparedStatement = null
    var moveHisEntity: SQMoveHistoryEntity = null
    var salesStandEnty: SQSalesInfoEntity = null
    var salesPromoEnty: SQSalesInfoEntity = null
    var salesSellOutEntity: SQSalesInfoEntity = null
    var salesMonSellOutEntity: SQSalesInfoEntity = null
    var salesDepotTransfEntity: SQSalesInfoEntity = null
    var moveHistEntity: SQMoveHistoryEntity = null
    var addlInfoEntity: SQAdlOrderInfoEntity = null
    var prevAVG = ArtVarGeb(0, 0, 0)
    var sellStockSales = 0
    val artSalesInfoMap = HashMap[ArtVarGeb, (ListBuffer[SQSalesInfoEntity], SQMoveHistoryEntity, SQAdlOrderInfoEntity)]()

    try {
      val stid= selFLEnty.sid.split("-").head.trim().toInt
      prstt = con.prepareStatement(getStoreSalesInfoQry + selFLEnty.getWhereClauseStoreSalesInfoQry)
      log.debug(" getStoreSalesInfoQry :" + getStoreSalesInfoQry.toString()+ selFLEnty.getWhereClauseStoreSalesInfoQry)
      prstt.setInt(1, eksgId)
      prstt.setInt(2, selFLEnty.storeHierLfd.toInt)
      prstt.setDate(3, DateUtil.toSqlDate(selFLEnty.ordDay))
      prstt.setDate(4, DateUtil.toSqlDate(selFLEnty.ordDay))

      val rs = prstt.executeQuery()
      while (rs.next()) {
        val artNr = rs.getInt("ARTNR")
        val varNr = rs.getInt("VAR")
        val gebiNr = rs.getInt("GEBINR")
        val sortGrpNr = rs.getInt("sgNr")
        val promoId= rs.getLong("promoid")
        val promoBudget= rs.getFloat("promobudget")
        val promoSales= rs.getFloat("PSALES")
        val gmsStNO = rs.getInt("stNo")
        if (ArtVarGeb(artNr, varNr, gebiNr) != prevAVG) {
          if (prevAVG.artNo != 0) {
            artSalesInfoMap.+=(prevAVG -> (ListBuffer(salesStandEnty, salesPromoEnty, salesSellOutEntity, salesMonSellOutEntity, salesDepotTransfEntity), moveHistEntity, addlInfoEntity))
          }
          salesStandEnty = new SQSalesInfoEntity(artNr, varNr, gebiNr, sortGrpNr, "STANDARD_SALES", 1)
          salesPromoEnty = new SQSalesInfoEntity(artNr, varNr, gebiNr, sortGrpNr, "PROMOTION_SALES", 2)
          salesMonSellOutEntity = new SQSalesInfoEntity(artNr, varNr, gebiNr, sortGrpNr, "MON_SELL_OUT_SALES", 3)
          salesSellOutEntity = new SQSalesInfoEntity(artNr, varNr, gebiNr, sortGrpNr, "SELL_OUT_SALES", 4)
          salesDepotTransfEntity = new SQSalesInfoEntity(artNr, varNr, gebiNr, sortGrpNr, "DEPO_TRANSFER_SALES", 5)
          moveHistEntity = SQMoveHistoryEntity(sortGrpNr, artNr, varNr, gebiNr,0f)
          addlInfoEntity = SQAdlOrderInfoEntity(artNr, varNr, gebiNr)

        }
        
         if(stid == gmsStNO)   promoArtList.foreach { ele =>  
                        if(ele.promotionId != 0.0 && ele.promotionId == promoId){
                        ele.budget = promoBudget
                        ele.abgang = promoSales 
                        }
                }

        var transDat = rs.getDate("TDATE")
        var totSales = rs.getString("TSALES")
        var promoSale = rs.getFloat("PSALES")
        var depoTransferSale = rs.getFloat("DTSALES")
        var stdSale = rs.getFloat("STSALES")
        var sellOutStock = rs.getFloat("SELLSTOCK")
        var sellOutStockSale = rs.getFloat("SELLSTOCKSALES")
        var sellOutDms = rs.getFloat("SELLDMS")
        
        val lastRcp = rs.getFloat("LASTRCP")
        val lastRcpCor = rs.getFloat("LASTRCPCOR")
        val lastStkCor = rs.getFloat("LASTSTKCOR")
        val lastRcpDate = if (rs.getDate("LASTRCPDAT") != null) DateUtil.toUtilDate(rs.getDate("LASTRCPDAT")) else null
        val lastRcpCorDate = if (rs.getDate("LASTRCPCORDAT") != null) DateUtil.toUtilDate(rs.getDate("LASTRCPCORDAT")) else null
        val lastStkDate = if (rs.getDate("LASTSTKDAT") != null) DateUtil.toUtilDate(rs.getDate("LASTSTKDAT")) else null
        val nextOrderDay = if (rs.getDate("nextorderday") != null) DateUtil.toUtilDate(rs.getDate("nextorderday")) else null
        val nextDelDat = if (rs.getDate("nextdelday1") != null) DateUtil.toUtilDate(rs.getDate("nextdelday1")) else null
        val nextDelDat2 = if (rs.getDate("nextdelday2") != null) DateUtil.toUtilDate(rs.getDate("nextdelday2")) else null
        val overNextOrderDay = if (rs.getDate("overnextorderday") != null) DateUtil.toUtilDate(rs.getDate("overnextorderday")) else null
        val overNextDelDay1 = if (rs.getDate("overnextdelday1") != null) DateUtil.toUtilDate(rs.getDate("overnextdelday1")) else null
        val overNextDelDay2 = if (rs.getDate("overnextdelday2") != null) DateUtil.toUtilDate(rs.getDate("overnextdelday2")) else null
        val menge_stk= rs.getFloat("menge_stk")
        val daysBetween = DateUtil.daysBetween(transDat, today)
        daysBetween match {
          case 1 =>
            {
              salesPromoEnty.sale_1 = promoSale
              salesStandEnty.sale_1 = stdSale
              salesDepotTransfEntity.sale_1 = depoTransferSale
              moveHistEntity = new SQMoveHistoryEntity(sortGrpNr, artNr, varNr, gebiNr, 0f ,(lastRcpDate, lastRcp), (lastRcpCorDate, lastRcpCor), (lastStkDate, lastStkCor), (today, 0))
              addlInfoEntity = SQAdlOrderInfoEntity(artNr, varNr, gebiNr, rs.getString("supplier"), rs.getString("orddays"), rs.getString("deldays"), rs.getInt("leadtime"), nextOrderDay, nextDelDat, nextDelDat2, overNextOrderDay, overNextDelDay1, overNextDelDay2)
              addlInfoEntity.menge_stk_=(menge_stk)
              
              salesSellOutEntity.sale_1 = sellOutStockSale
              salesSellOutEntity.stock = sellOutStock
              salesSellOutEntity.DMS = sellOutDms
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_1 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }
            }
          case 2 =>
            {
              salesPromoEnty.sale_2 = promoSale
              salesStandEnty.sale_2 = stdSale
              salesDepotTransfEntity.sale_2 = depoTransferSale
              salesSellOutEntity.sale_2 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_2 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }

            }
          case 3 =>
            {
              salesPromoEnty.sale_3 = promoSale
              salesStandEnty.sale_3 = stdSale
              salesDepotTransfEntity.sale_3 = depoTransferSale
              salesSellOutEntity.sale_3 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_3 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }

            }
          case 4 =>
            {

              salesPromoEnty.sale_4 = promoSale
              salesStandEnty.sale_4 = stdSale         
              salesDepotTransfEntity.sale_4 = depoTransferSale
              salesSellOutEntity.sale_4 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_4 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }

            }
          case 5 =>
            {
              salesPromoEnty.sale_5 = promoSale
              salesStandEnty.sale_5 = stdSale         
              salesDepotTransfEntity.sale_5 = depoTransferSale
              salesSellOutEntity.sale_5 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_5 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }

            }
          case 6 =>
            {
              salesPromoEnty.sale_6 = promoSale
              salesStandEnty.sale_6 = stdSale         
              salesDepotTransfEntity.sale_6 = depoTransferSale
              salesSellOutEntity.sale_6 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_6 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }

            }
          case 7 =>
            {
              salesPromoEnty.sale_7 = promoSale
              salesStandEnty.sale_7 = stdSale         
              salesDepotTransfEntity.sale_7 = depoTransferSale
              salesSellOutEntity.sale_7 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_7 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }

            }
          case 8 =>
            {
              salesPromoEnty.sale_8 = promoSale
              salesStandEnty.sale_8 = stdSale         
              salesDepotTransfEntity.sale_8 = depoTransferSale
              salesSellOutEntity.sale_8 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_8 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }
 
            }
          case 9 =>
            {
              salesPromoEnty.sale_9 = promoSale
              salesStandEnty.sale_9 = stdSale         
              salesDepotTransfEntity.sale_9 = depoTransferSale
              salesSellOutEntity.sale_9 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_9 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }
            }
          case 10 =>
            {
              salesPromoEnty.sale_10 = promoSale
              salesStandEnty.sale_10 = stdSale         
              salesDepotTransfEntity.sale_10 = depoTransferSale
              salesSellOutEntity.sale_10 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_10 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }

            }
          case 11 =>
            {
              salesPromoEnty.sale_11 = promoSale
              salesStandEnty.sale_11 = stdSale         
              salesDepotTransfEntity.sale_11 = depoTransferSale
              salesSellOutEntity.sale_11 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_11 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }

            }
          case 12 =>
            {
              salesPromoEnty.sale_12 = promoSale
              salesStandEnty.sale_12 = stdSale         
              salesDepotTransfEntity.sale_12 = depoTransferSale
              salesSellOutEntity.sale_12 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_12 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }

            }
          case 13 =>
            {
              salesPromoEnty.sale_13 = promoSale
              salesStandEnty.sale_13 = stdSale         
              salesDepotTransfEntity.sale_13 = depoTransferSale
              salesSellOutEntity.sale_13 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_13 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }

            }
          case 14 =>
            {
              salesPromoEnty.sale_14 = promoSale
              salesStandEnty.sale_14 = stdSale         
              salesDepotTransfEntity.sale_14 = depoTransferSale
              salesSellOutEntity.sale_14 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_14 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }

            }
          case 15 =>
            {
              salesPromoEnty.sale_15 = promoSale
              salesStandEnty.sale_15 = stdSale         
              salesDepotTransfEntity.sale_15 = depoTransferSale
              salesSellOutEntity.sale_15 = sellOutStockSale
              if(sellOutStockSale != 0f){
               salesMonSellOutEntity.sale_15 = promoSale + stdSale + depoTransferSale - sellOutStockSale
              }
  
            }

          case _ => //
        }

        prevAVG = ArtVarGeb(artNr, varNr, gebiNr)
        salesSellOutEntity.sales = sellStockSales
      }
      if (prevAVG.artNo != 0) {
        artSalesInfoMap.+=(prevAVG -> (ListBuffer(salesStandEnty, salesPromoEnty, salesSellOutEntity, salesMonSellOutEntity, salesDepotTransfEntity), moveHistEntity, addlInfoEntity))
      }

      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getSgArticleInfo4ArtList() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getSgArticleInfo4ArtList() failed:", e)
        throw e
      }
    } finally {
      if (prstt != null) prstt.close()
    } //end of finally

    artSalesInfoMap
  } // end of getSgArticleInfo4ArtList

  /* 
   * This method is used to get the Store lead time definitions for the given Order Schema
   

  def getOSStores(params: StoreQtySelectedFilterEntity, con: Connection) = {
    var pStmt: PreparedStatement = null
    var osStores = new ListBuffer[OSStoreEntity]()
    var osArtStores = HashMap[ArtVarGeb, (OSStoreEntity, Date, Date)]()
    try {
      pStmt = con.prepareStatement(osSheduleArtQry)
      pStmt.setInt(1, RootApp.vl_HierLfd)
      pStmt.setInt(2, params.storeHierLfd.toInt)
      val rs = pStmt.executeQuery()
      val stInfo = RootApp.proxyMD.getStoreInfoMap()

      while (rs.next()) {
        val validFrom = rs.getDate("validfrom")
        val validUntil = rs.getDate("validuntil")
        var artNr = rs.getInt("artNr")
        var varNr = rs.getInt("varNr")
        var gebiNr = rs.getInt("gebiNr")

        var stHLfd = Option(rs.getInt("stHLfd"))
        var stNr = Option(rs.getInt("stNr"))
        if (rs.wasNull()) { stHLfd = None; stNr = None }
        val stHierLfd = if (stHLfd == None || stHLfd.get == RootApp.vl_HierLfd) None else Some(stHLfd.get)
        //the store name is not used for display so it is set as empty string
        var osStoreEntity = OSStoreEntity(false, 0, None, stNr, "", stHierLfd) //if (stHLfd != None) Some(stHLfd.get) else None
        val osDLt1 = Option(rs.getInt("osDLt1"))
        var osDLt2 = Option(rs.getInt("osDLt2"))
        if (rs.wasNull()) osDLt2 = None
        osStoreEntity.schedId = rs.getInt("schedId")
        osStoreEntity._LT1 = osDLt1
        osStoreEntity._LT2 = osDLt2
        osStoreEntity._bestelltag_Mo = if (rs.getInt("od1Mo") == 0) false else true
        osStoreEntity._bestelltag_Di = if (rs.getInt("od1Di") == 0) false else true
        osStoreEntity._bestelltag_Mi = if (rs.getInt("od1Mi") == 0) false else true
        osStoreEntity._bestelltag_Do = if (rs.getInt("od1Do") == 0) false else true
        osStoreEntity._bestelltag_Fr = if (rs.getInt("od1Fr") == 0) false else true
        osStoreEntity._bestelltag_Sa = if (rs.getInt("od1Sa") == 0) false else true
        osStoreEntity._bestelltag_So = if (rs.getInt("od1So") == 0) false else true
        osStoreEntity._zweitelief_Mo = if (rs.getInt("od2Mo") == 0) false else true
        osStoreEntity._zweitelief_Di = if (rs.getInt("od2Di") == 0) false else true
        osStoreEntity._zweitelief_Mi = if (rs.getInt("od2Mi") == 0) false else true
        osStoreEntity._zweitelief_Do = if (rs.getInt("od2Do") == 0) false else true
        osStoreEntity._zweitelief_Fr = if (rs.getInt("od2Fr") == 0) false else true
        osStoreEntity._zweitelief_Sa = if (rs.getInt("od2Sa") == 0) false else true
        osStoreEntity._zweitelief_So = if (rs.getInt("od2So") == 0) false else true

        var lt1Mo = Option(rs.getInt("lt1Mo"))
        if (rs.wasNull()) lt1Mo = None
        osStoreEntity._lieferzeit1_Mo = lt1Mo
        var lt1Di = Option(rs.getInt("lt1Di"))
        if (rs.wasNull()) lt1Di = None
        osStoreEntity._lieferzeit1_Di = lt1Di
        var lt1Mi = Option(rs.getInt("lt1Mi"))
        if (rs.wasNull()) lt1Mi = None
        osStoreEntity._lieferzeit1_Mi = lt1Mi
        var lt1Do = Option(rs.getInt("lt1Do"))
        if (rs.wasNull()) lt1Do = None
        osStoreEntity._lieferzeit1_Do = lt1Do
        var lt1Fr = Option(rs.getInt("lt1Fr"))
        if (rs.wasNull()) lt1Fr = None
        osStoreEntity._lieferzeit1_Fr = lt1Fr
        var lt1Sa = Option(rs.getInt("lt1Sa"))
        if (rs.wasNull()) lt1Sa = None
        osStoreEntity._lieferzeit1_Sa = lt1Sa
        var lt1So = Option(rs.getInt("lt1So"))
        if (rs.wasNull()) lt1So = None
        osStoreEntity._lieferzeit1_So = lt1So
        var lt2Mo = Option(rs.getInt("lt2Mo"))
        if (rs.wasNull()) lt2Mo = None
        osStoreEntity._lieferzeit2_Mo = lt2Mo
        var lt2Di = Option(rs.getInt("lt2Di"))
        if (rs.wasNull()) lt2Di = None
        osStoreEntity._lieferzeit2_Di = lt2Di
        var lt2Mi = Option(rs.getInt("lt2Mi"))
        if (rs.wasNull()) lt2Mi = None
        osStoreEntity._lieferzeit2_Mi = lt2Mi
        var lt2Do = Option(rs.getInt("lt2Do"))
        if (rs.wasNull()) lt2Do = None
        osStoreEntity._lieferzeit2_Do = lt2Do
        var lt2Fr = Option(rs.getInt("lt2Fr"))
        if (rs.wasNull()) lt2Fr = None
        osStoreEntity._lieferzeit2_Fr = lt2Fr
        var lt2Sa = Option(rs.getInt("lt2Sa"))
        if (rs.wasNull()) lt2Sa = None
        osStoreEntity._lieferzeit2_Sa = lt2Sa
        var lt2So = Option(rs.getInt("lt2So"))
        if (rs.wasNull()) lt2So = None
        osStoreEntity._lieferzeit2_So = lt2So
        osStores.append(osStoreEntity)
        val avg = ArtVarGeb(artNr, varNr, gebiNr)
        if (osArtStores.contains(avg)) {
          if (stHierLfd != None)
            osArtStores.+=(avg -> (osStoreEntity, validFrom, validUntil))
        } else { osArtStores.+=(avg -> (osStoreEntity, validFrom, validUntil)) }
      } //end of while			
      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error("Getting the OS Stores failed", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting the OS Stores failed", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of try"

    osArtStores
  }

  def setOrdndDeliveryDay(hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], params: StoreQtySelectedFilterEntity, con: Connection) {
    try {

      val osArtStoreMap = getOSStores(params, con)
      log.info("osArtStoreMap size : " + osArtStoreMap.size)
      val osStoreGroup = (ListBuffer().++=(osArtStoreMap.map(_._2))).distinct
      log.info("osStoreGroup size : " + osStoreGroup.size)
      val osSheduleMap = HashMap[(OSStoreEntity, Date, Date), (ListBuffer[Int], ListBuffer[Int], Int)]()

      osStoreGroup.foreach { ele =>
        {
          val orderDayMap = ListBuffer(0, 0, 0, 0, 0, 0, 0)
          val deliverDayMap = ListBuffer(0, 0, 0, 0, 0, 0, 0)
          var leadTime = 0
          leadTime = if (ele._1._LT1 != None) ele._1._LT1.get else 0
          val odm = new TwoWeeks(ele._1, params.ordDay, ele._2, ele._3).orderDayMap

          odm.foreach(ele => {
            if (ele._2._1 != None) {
              setFlagBasedOnDay(DateUtil.dateFormatWithDay.format(ele._2._1.get.orderDay), orderDayMap)
              setFlagBasedOnDay(DateUtil.dateFormatWithDay.format(ele._2._1.get.deliveryDay1), deliverDayMap)
            }
          })
          osSheduleMap.+=(ele -> (orderDayMap, deliverDayMap, leadTime))
        }
      }

      //osSheduleMap.+=(kv)

      hmSQrdInf.foreach(ele => {
        osArtStoreMap.contains(ele._1) match {
          case true => {
            val osStoreDetails = osArtStoreMap.get(ele._1).get
            if (osSheduleMap.keySet.contains(osStoreDetails)) {
              val shedule = osSheduleMap.get(osStoreDetails).get
              ele._2.adlInfoEntity = new SQAdlOrderInfoEntity(ele._1.artNo, ele._1.varNo, ele._1.gebNo, 0, shedule._1.mkString, shedule._2.mkString, shedule._3)
            } else ele._2.adlInfoEntity = new SQAdlOrderInfoEntity(ele._1.artNo, ele._1.varNo, ele._1.gebNo, 0)
          }
          case false => ele._2.adlInfoEntity = new SQAdlOrderInfoEntity(ele._1.artNo, ele._1.varNo, ele._1.gebNo, 0)

        }

      })

    } catch {
      case ex: Exception => log.error("setOrdndDelDay failed", ex)
    }
  }

  def setFlagBasedOnDay(day: String, weekDayMap: ListBuffer[Int]) {
    day.substring(0, 3) match {
      case "Mon" =>
        {
          weekDayMap(0) = 1

        }
      case "Tue" =>
        {
          weekDayMap(1) = 1
        }
      case "Wed" =>
        {
          weekDayMap(2) = 1
        }
      case "Thu" =>
        {
          weekDayMap(3) = 1
        }
      case "Fri" =>
        {
          weekDayMap(4) = 1
        }
      case "Sat" =>
        {
          weekDayMap(5) = 1
        }
      case "Sun" =>
        {
          weekDayMap(6) = 1
        }
    }
  }

*/
  /** Get all open order for the store*/
  def getOpenOrdersList(params: StoreQtySelectedFilterEntity, eksgId: Int, con: Connection, hmFilterdArtMD: HashMap[ArtVarGeb, ArticleInfoEntity]) = {
    var pStmt: PreparedStatement = null
    var allOpenOrdList = ListBuffer[SQOpenOrderArticleEntity]()
    var openOrderlist = ListBuffer[SQOpenOrderArticleEntity]()
    try {
     val openOrdersQuery = if(isMovieEnable) getOpenOrdersQryForMovie else getOpenOrdersQry
      log.debug(" getOpenOrdersQry" + openOrdersQuery)
      pStmt = con.prepareStatement(openOrdersQuery)
      pStmt.setInt(1, params.storeHierLfd.toInt)
      pStmt.setInt(2, eksgId)
      pStmt.setInt(3, params.storeHierLfd.toInt)
      pStmt.setInt(4, eksgId)
      pStmt.setInt(5, params.storeHierLfd.toInt)
      //pStmt.setInt(6, eksgId)
      pStmt.setInt(6, params.puar.toInt)
      val rs = pStmt.executeQuery()
      while (rs.next()) {
        val ordType = rs.getString("ordtype")
        val ordStatus = rs.getString("status")
        val wishQty1 = rs.getFloat("wish1")
        val wishQty2 = rs.getFloat("wish2")
        val wishQty3 = rs.getFloat("wish3")
        val wishQty4 = rs.getFloat("wish4")
        
        var ordQty1 = rs.getFloat("ordqty1")
        var ordQty2 = rs.getFloat("ordqty2")
        var ordQty3 = rs.getFloat("ordqty3")
        var ordQty4 = rs.getFloat("ordqty4")
        var colorCode = ""
        if((ordType == "BBST" || ordType == "STAS")){
        if(wishQty1 <= 0 && ordQty1 > 0) colorCode = "P" else colorCode = "B"
        if ((ordType == "BBST" || ordType == "STAS") && wishQty1 > 0 && ordQty1 > 0 && ordStatus != "EXP" && ordStatus != "EPR") { ordQty1 = wishQty1; colorCode = "R" }
        if ((ordType == "STAS") && wishQty2 > 0   && ordQty2 > 0 && ordStatus != "EXP" && ordStatus != "EPR") { ordQty2 = wishQty2; colorCode = "R" }
        if ((ordType == "STAS") && wishQty3 > 0   && ordQty3 > 0 && ordStatus != "EXP" && ordStatus != "EPR") { ordQty3 = wishQty3; colorCode = "R" }
        if ((ordType == "STAS") && wishQty4 > 0   && ordQty4 > 0 && ordStatus != "EXP" && ordStatus != "EPR") { ordQty4 = wishQty4; colorCode = "R" }
        if((wishQty1 > 0 && ordQty1 > 0 ) && (ordStatus == "EPR" || ordStatus == "EXP" )) colorCode = "G"              
        }else
        { if (ordType == "IMP") { colorCode = "R" } //The COT TIME 2 orders which are not yet processed by IMP process
        else if (ordType == "DSD" && (ordStatus == "IWO" || ordStatus == "RUN"))  colorCode = "R"
        else if (ordType == "DSD" && ordStatus == "EXP")  colorCode = "G"
        else if (ordType == "SSSO") colorCode = "G"
        else if (wishQty1 <= 0 && ordQty1 > 0) colorCode = "P"
        else colorCode = "B" }
        
        val orderDay = if(isMovieEnable) rs.getDate("orderDay") else today
        
        if(ordQty1>0) allOpenOrdList.+=(SQOpenOrderArticleEntity(rs.getInt("sgNr"), rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"), rs.getString("ordtype"), 0, orderDay, rs.getDate("delDay"), rs.getFloat("wish1"), ordQty1, 0L, rs.getLong("ordNr1"), rs.getString("status"), colorCode))
       if(ordQty2>0 && ordType == "STAS") allOpenOrdList.+=(SQOpenOrderArticleEntity(rs.getInt("sgNr"), rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"), rs.getString("ordtype"), 0, orderDay, rs.getDate("delDay"), rs.getFloat("wish2"), ordQty2, 0L, rs.getLong("ordNr2"), rs.getString("status"), colorCode))
       if(ordQty3>0 && ordType == "STAS") allOpenOrdList.+=(SQOpenOrderArticleEntity(rs.getInt("sgNr"), rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"), rs.getString("ordtype"), 0, orderDay, rs.getDate("delDay"), rs.getFloat("wish3"), ordQty3, 0L, rs.getLong("ordNr3"), rs.getString("status"), colorCode))
       if(ordQty4>0 && ordType == "STAS") allOpenOrdList.+=(SQOpenOrderArticleEntity(rs.getInt("sgNr"), rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"), rs.getString("ordtype"), 0, orderDay, rs.getDate("delDay"), rs.getFloat("wish4"), ordQty4, 0L, rs.getLong("ordNr4"), rs.getString("status"), colorCode))
      
	  if(ordType == "DSD" && ordQty1==0.0) allOpenOrdList.+=(SQOpenOrderArticleEntity(rs.getInt("sgNr"), rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"), rs.getString("ordtype"), 0, orderDay, rs.getDate("delDay"), rs.getFloat("wish1"), ordQty1, 0L, rs.getLong("ordNr1"), rs.getString("status"), colorCode))
      }
      val openOrdersPred=allOpenOrdList.partition { ele => ele.ordType == "PRED" }
      
      var openOrds = ListBuffer[SQOpenOrderArticleEntity]()
    /* ufm -1080 changes  --using distinct removing multiple distributiosn with all same values so here we are adding order qty and displaying new record in open orders*/  
     val openOrdersWithDuplicate= openOrdersPred._2.groupBy { ele => (ele.orderNr, ele.artNr, ele.varNr, ele.gebiNr, ele.wishQty, ele.deliveryDate, ele.ordType,ele.status)}
     openOrdersWithDuplicate.foreach(ele =>{
       if(ele._2.size >1){
       val newORds = ele._2.filter(ele => ele.status.equals("NEW")).distinct
       val ordQTY=  ele._2.filter(ele => ele.status !="NEW").foldLeft(0f)(_ + _.OrdQty)
       ele._2.map { ele =>ele.OrdQty =ordQTY }
         openOrds.++=(ele._2)
         openOrds.++=(newORds)
       }
       else openOrds.++=(ele._2)
    })
    
    
      var allOpenOrdListNew= (openOrdersPred._1 ++=(openOrds.distinct))    
     
      allOpenOrdListNew.foreach(ele => {
        if (hmFilterdArtMD.contains(ele.avg)) {
          val artEnty = hmFilterdArtMD.get(ele.avg).get
          ele.sgNr = artEnty.sgNr
        }
      })
      
      

      allOpenOrdListNew.groupBy(ele => (ele.orderNr, ele.artNr, ele.varNr, ele.gebiNr, ele.wishQty, ele.deliveryDate, ele.ordType)).foreach(ele =>
        if (ele._2.size > 1 && (ele._1._7 == "BBST" || ele._1._7 == "STAS")) {
          val newStatusList = ele._2.filterNot(ele => ele.status == "EPR" || ele.status == "EXP")
          val expStatusList = ele._2.filter(ele => ele.status == "EPR" || ele.status == "EXP")
          if (!newStatusList.isEmpty && !expStatusList.isEmpty) openOrderlist.++=(expStatusList)
          else if (newStatusList.isEmpty && !expStatusList.isEmpty) openOrderlist.++=(expStatusList)
          else if (!newStatusList.isEmpty && expStatusList.isEmpty) openOrderlist.++=(newStatusList)
        } else openOrderlist.++=(ele._2))

      if (rs != null) rs.close
    } catch {
      case sqlEx: SQLException => log.error("getOpenOrdersList failed", sqlEx)
      case ex: Exception       =>      log.error("getOpenOrdersList failed", ex)
    } finally {
      if (pStmt != null) pStmt.close
    }
    openOrderlist
  }

  /**To get the moq and  factor   for that DC and article */
  def getSuppName(suppNo: String, con: Connection, selFLEnty: StoreQtySelectedFilterEntity): String = {
    var rs: java.sql.ResultSet = null
    var pstmt: PreparedStatement = null
    var suppName = ""
    try {
      pstmt = con.prepareStatement(suppNameQry)
      /* set the input values */
      pstmt.setDate(1, DateUtil.toSqlDate(selFLEnty.ordDay))
      pstmt.setInt(2, suppNo.toInt)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        suppName = rs.getString("suppName")
      } //end of while  

    } catch {
      case sqlE: SQLException => {
        log.error(" getSuppName()  failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getSuppName()  failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
    suppName
  } //end of getSuppMOQAndFactor 
  
  /* To get store tour selection based on the filter orderday and puar */
  def getStoreTourSelection(selFLEnty: StoreQtySelectedFilterEntity): (Boolean,Boolean,Boolean,Boolean) = {
    var rs: java.sql.ResultSet = null
    var pstmt: PreparedStatement = null
    var con: Connection = null
    con = RootApp.datasource.getConnection()
    var tourSelection = (true,false,false,false)
    try {
      pstmt = con.prepareStatement(storeTourSelection)
      /* set the input values */
      pstmt.setInt(1,selFLEnty.puar.toInt)
      pstmt.setInt(2,selFLEnty.storeHierLfd.toInt)
      pstmt.setDate(3, DateUtil.toSqlDate(selFLEnty.ordDay))    
      
      rs = pstmt.executeQuery()
      while (rs.next()) {
        val tour1 = rs.getBoolean("tour1")
        val tour2 = rs.getBoolean("tour2")
        val tour3 = rs.getBoolean("tour3")
        val tour4 = rs.getBoolean("tour4")      
        
        tourSelection=(tour1,tour2,tour3,tour4)
      } //end of while  

    } catch {
      case sqlE: SQLException => {
        log.error(" getStoreTourSelection()  failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getStoreTourSelection()  failed:", e)
        throw e
      }
    } finally {
      if (con != null) con.close()
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
    tourSelection
  } //end of getStoreTourSelection

  /**Get EksgId by using puar */
  def getEksgId(puar: Int, con: Connection): Int = {
    val pStmt = con.prepareStatement("select eksg_xd_id from zb_eksg_xd where eksg = ?")
    var rs: ResultSet = null
    var eksgId = 0
    try {
      log.debug("getEksgId() : select eksg_xd_id from zb_eksg_xd where eksg =?")

      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        eksgId = rs.getInt("eksg_xd_id")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getEksgId() operation is  failed:", sqlE)
        log.error(sqlE.getMessage(), sqlE)
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:", e)
        log.error(e.getMessage(), e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    eksgId
  } //end of getEksgId
  
  /**Get spt_dist_kz by using puar */
  /*def getSptDistKz(puar: Int): Int = {
    val con = RootApp.datasource.getConnection()
    val pStmt = con.prepareStatement("select spt_dist_kz from zb_eksg_xd where eksg = ?")
    var rs: ResultSet = null
    var spt_dist_kz = 0
    try {
      log.debug("getSptDistKz() : select spt_dist_kz from zb_eksg_xd where eksg =?")

      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        spt_dist_kz = rs.getInt("spt_dist_kz")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getEksgId() operation is  failed:", sqlE)
        log.error(sqlE.getMessage(), sqlE)
      }
      case e: Exception => {
        log.error("getSptDistKz() operation is failed:", e)
        log.error(e.getMessage(), e)
      }
    } finally {
      if(con != null) con.close()
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      
    } //end of finally
   spt_dist_kz
  } //end of getSptDistKz
*/  
  /**Get getReleaseButtonStatus by using puar */
  def getReleaseButtonStatus(puar: Int): Boolean = {
    
    var con: Connection = null   
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var buttonStatus = false
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement("select SQS_RELEASE from zb_eksg_xd where eksg = ?")
      log.debug("getReleaseButtonStatus() : select SQS_RELEASE from zb_eksg_xd where eksg = ?")
      pstmt.setInt(1, puar)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        buttonStatus = if(rs.getInt("SQS_RELEASE") == 0) false else true
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getReleaseButtonStatus() operation is  failed:", sqlE)
        log.error(sqlE.getMessage(), sqlE)
      }
      case e: Exception => {
        log.error("getReleaseButtonStatus() operation is failed:", e)
        log.error(e.getMessage(), e)
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    buttonStatus
  } //end of getEksgId
  
  /**Get CFA number check  by using puarchase area  */
  def getCFACheck(puar: Int): Boolean = {
    
    var con: Connection = null   
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var cfaCheck = false
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement("select CFA_TO_SG from zb_eksg_xd where eksg = ?")
      log.debug("getCFACheck() : select CFA_TO_SG from zb_eksg_xd where eksg = ?")
      pstmt.setInt(1, puar)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        cfaCheck = if(rs.getInt("CFA_TO_SG") == 1 ) true else false
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getCFACheck() operation is  failed:", sqlE)
        log.error(sqlE.getMessage(), sqlE)
      }
      case e: Exception => {
        log.error("getCFACheck() operation is failed:", e)
        log.error(e.getMessage(), e)
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    cfaCheck
  } //end of getCFACheck
  
  def setCotTimes(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {

    var prst: PreparedStatement = null
    var rs: ResultSet = null
    val cotTimesByPro = HashMap[Long, (String, String)]()
    val cotTimesByProWitSID = HashMap[Long, (String, String)]()
    try {
      val storeHierlfd=params.storeHierLfd
      val projectIdString = hmSQrdInf.values.map(_.projetId).toList.distinct.mkString(",")
      val cotQry = cotTimeQry(projectIdString,storeHierlfd)
   
      log.debug(" cotTimeQry:" + cotQry)
      prst = con.prepareStatement(cotQry)
	  prst.setDate(1, DateUtil.toSqlDate(params.ordDay))
      rs = prst.executeQuery()
      
      while (rs.next() ) {
        val cot1 = rs.getString("COT1")
        val cot2 =  rs.getString("COT2")
          if(rs.getInt("SID") != 0)cotTimesByProWitSID.+=(rs.getLong("proId") -> (cot1, cot2)) else cotTimesByPro.+=(rs.getLong("proid") -> (cot1, cot2))
      } 
      
      val cotMap = if(cotTimesByProWitSID.size > 0 ) cotTimesByProWitSID else  cotTimesByPro
      hmSQrdInf.values.groupBy(_.projetId).map(ele => cotMap.contains(ele._1) match {
        case true => {
          val cot1 = cotMap.get(ele._1).get._1; val cot2 = cotMap.get(ele._1).get._2
          ele._2.foreach(entity => { entity.cot1 = cot1; entity.cot2 = cot2 })
        }
        
       
        case false => log.error("cot times not found for project Id " + ele._1)
      })
   
    } catch {
      case sqlE: SQLException => {
        log.error("setCotTimes() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setCotTimes() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()

    } //end of finally
  } // end of setCotTimes

  def getCutoffTimes(stMD: scala.collection.immutable.HashMap[Int, StoreInfoEntity]): HashMap[String, HashMap[String, ListBuffer[(String, String, String)]]] = {
    val con = RootApp.datasource.getConnection()
    var cot1: String = null
    var cot2: String = null
    var projID: String = null
    var eksg: String = null
    var assortmentWithSameTimeList = HashMap[String, HashMap[String, ListBuffer[(String, String, String)]]]()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      pstmt = con.prepareStatement(assortmentLevelCutoffTimes)
      rs = pstmt.executeQuery()
      while(rs.next){
        eksg = rs.getString("EKSG")
        cot1 = rs.getString("COT1")
        cot2 = rs.getString("COT2")
        projID = rs.getString("projekt_xd_id")
        val sid = if(stMD.contains(rs.getInt("sid")))stMD.get(rs.getInt("sid")).get.stNr.toString else "0"
        val cutoffEnty = (cot1, cot2, projID)
        if (!assortmentWithSameTimeList.contains(eksg)){ assortmentWithSameTimeList += (eksg -> HashMap(sid -> ListBuffer(cutoffEnty)))}
        else {
          val stCotMap = assortmentWithSameTimeList.get(eksg).get
          if(stCotMap.contains(sid)) stCotMap.get(sid).get.+=(cutoffEnty) else stCotMap.+=(sid -> ListBuffer(cutoffEnty) )
          }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("  unable to load the cutoff times  due to sql exception", sqlE)
      }
      case e: Throwable => {
        log.error(" failed to load the cutoff times ", e)
      }
    } finally {
      if (rs != null) rs.close();
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try       
    assortmentWithSameTimeList
  } //end of getCutoffTimes
  
    def getAssortmentsofSametime(puar: String, cot: String): ListBuffer[String] = {

    var assortList = new ListBuffer[String]
    var assortId: String = null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    val con = RootApp.datasource.getConnection()
    try {

      val pstmt = con.prepareStatement(AssortmentsofSametime)
      pstmt.setString(1, puar)
      pstmt.setString(2, cot)
      pstmt.setString(3, puar)
      pstmt.setString(4, cot)
      val rs = pstmt.executeQuery()

      while (rs.next) {
        assortId = rs.getString("project_id")
        assortList += assortId

      }
    } catch {

      case sqlE: SQLException => {
        log.error("  unable to load the cutoff times  due to sql exception", sqlE)

      }
      case e: Throwable => {
        log.error(" failed to load the cutoff times ", e)

      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try 
    assortList
  }
    
    
  def getAssortmentsOfFinStatusInImport(puar: String, storeHierLfd: String, cutOff: Int): ListBuffer[String] = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var assortFinList = new ListBuffer[String]
    var assortId: String = null
    val con = RootApp.datasource.getConnection()

    try {

      val pstmt = con.prepareStatement(AssortmentsOfFinStatusInImport)
      pstmt.setInt(1, puar.toInt)
      pstmt.setInt(2, storeHierLfd.toInt)
      pstmt.setInt(3, cutOff)

      val rs = pstmt.executeQuery()

      while (rs.next) {
        assortId = rs.getString("project_id")
        if(assortId!=null)
        assortFinList += assortId

      }
    } catch {

      case sqlE: SQLException => {
        log.error("  unable to load the cutoff times  due to sql exception", sqlE)
      }
      case e: Throwable => {
        log.error(" failed to load the cutoff times ", e)

      }

    } finally {

      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try 
    assortFinList
  } 
  
  
   def setSkuId(params: StoreQtySelectedFilterEntity,hmSQInf: HashMap[ArtVarGeb, StoreQtyArticleEntity]) = {
    val con = RootApp.datasource.getConnection()
    var stmt: CallableStatement = null
    try {
       stmt = con.prepareCall("{? = call zb450k01.get_sku_vkGebiNr(?,?,?,?,?)}")
       val vlHierLfd = RootApp.vl_HierLfd
       
      hmSQInf.filter(_._2.skuBdl ==0).foreach(art => {
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.INTEGER)
      //set Input parameters
      stmt.setInt(2, art._2.artNr)
      stmt.setInt(3,art._2.varNr)
      stmt.setInt(4,art._2.gebiNr)
      stmt.setInt(5,vlHierLfd)
      stmt.setDate(6, DateUtil.toSqlDate(params.ordDay))
      
      // Execute the procedure call 
       stmt.execute()
      val skuId = stmt.getInt(1)
      art._2.skuBdl_=(skuId)
      
      })
    } catch {
      case ex: Exception => log.error("setSkuId for a given filter criteria is failed:", ex)
    } finally {
      if (con != null) con.close
      if (stmt != null) con.close
    }
  }

  
       
       /**
   * To set the VK selling prices to articles
   * Actor system calls to fetch selling price is disabled with this call
   */
  def setVKPrice(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity]) = future{
     var con: Connection = null
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try { 
      con = RootApp.datasource.getConnection()
      con.setAutoCommit(false)
      
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI_SUPP (art_nr,var ,gebi_nr, hier_lfd, gueltig_ab,gueltig_bis ) values( ?,?,?,?,?,? )")
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      hmSQrdInf.foreach(ele => {

        prstIns.setInt(1, ele._2.artNr)
        prstIns.setInt(2, ele._2.varNr)
        prstIns.setInt(3, ele._2.gebiNr)
        prstIns.setInt(4, params.storeHierLfd.toInt)
        prstIns.setDate(5, if (ele._2.delDay1 != null) DateUtil.toSqlDate(ele._2.delDay1) else null)
        prstIns.setDate(6, if (ele._2.delDay2 != null) DateUtil.toSqlDate(ele._2.delDay2) else null)
        prstIns.addBatch()
      }) //end of foreach
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI

      /**Geting the selling prices for the articles list*/
      prst = con.prepareStatement(vkPriceQry)
	  prst.setDate(1, DateUtil.toSqlDate(params.ordDay))
      rs = prst.executeQuery()

      while (rs.next) {
        val artId = ArtVarGeb(rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr"))
        hmSQrdInf.contains(artId) match {
          case true => {
            val artEntity = hmSQrdInf.get(artId).get; artEntity.vkSellPrice_=(rs.getFloat("vkprice_today"))
            artEntity.vkSellPriceDD1_=(rs.getFloat("vkprice_delday1")); artEntity.vkSellPriceDD2_=(rs.getFloat("vkprice_delday2"))
          }
          case _ =>
          /** article not found*/
        }
      }

      /**To set the promotion price if the article is under promotion*/
      if (!promoArtEntityList.isEmpty) {
        hmSQrdInf.foreach(eleArt => {
          eleArt._2.isPromotionActive match {
            case true => {
              var promoEntity4DelDay = promoArtEntityList.filter(promoEntity => (promoEntity.avg == eleArt._2.avg && (params.ordDay.compareTo(promoEntity.validFrom) >= 0 && params.ordDay.compareTo(promoEntity.validTo) <= 0)))
              if (!promoEntity4DelDay.isEmpty) eleArt._2.vkSellPrice_=(promoEntity4DelDay.head.promotionPrice)
              promoEntity4DelDay = promoArtEntityList.filter(promoEntity => (promoEntity.avg == eleArt._2.avg && (eleArt._2.delDay1.compareTo(promoEntity.validFrom) >= 0 && eleArt._2.delDay1.compareTo(promoEntity.validTo) <= 0)))
              if (!promoEntity4DelDay.isEmpty) eleArt._2.vkSellPriceDD1_=(promoEntity4DelDay.head.promotionPrice)
              if (eleArt._2.delDay2 != null) {
                promoEntity4DelDay = promoArtEntityList.filter(promoEntity => (promoEntity.avg == eleArt._2.avg && (eleArt._2.delDay2.compareTo(promoEntity.validFrom) >= 0 && eleArt._2.delDay2.compareTo(promoEntity.validTo) <= 0)))
                if (!promoEntity4DelDay.isEmpty) eleArt._2.vkSellPriceDD2_=(promoEntity4DelDay.head.promotionPrice)
              }
            }
            case false => {}
          }

        })
      }
      con.commit()

    } catch {
      case e: Exception => log.error("error occured in setVKPrice", e)
      con.rollback
    }
     finally {
      /* do finally operations */
       if(rs!=null)rs.close()
       if(prstIns!=null)prstIns.close()
       if(prst!=null)prst.close()
      if (con != null) con.close()
    } 

  }
  
   /**
   * 18.2.000 Article Blocking in Store Quantity screen 
   * To get the blocked articles Query for transaction tables based on filter criteria.
   */
  def getSqBlockdArt(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {
    var hmSQrdArtInf =  HashMap[ArtVarGeb, StoreQtyArticleEntity]()
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI_SUPP (art_nr,var ,gebi_nr, hier_lfd) values( ?,?,?,? )")
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      hmSQrdInf.foreach(ele => {

        prstIns.setInt(1, ele._2.artNr)
        prstIns.setInt(2, ele._2.varNr)
        prstIns.setInt(3, ele._2.gebiNr)
        prstIns.setInt(4, params.storeHierLfd.toInt)
        prstIns.addBatch()
      }) //end of foreach
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI

      /**Geting the blocked articles list*/
      prst = con.prepareStatement(sqBlockdArtQry)
      rs = prst.executeQuery()

      while (rs.next) {
        val artId = ArtVarGeb(rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr"))
        hmSQrdInf.contains(artId) match {
          case true => {
            hmSQrdInf.get(artId).get.blockArt_=( false)

          }
          case _ =>
          /** article not found*/
        }
      }
      
      hmSQrdArtInf = if(params.articleList == RootAppConstants.Blocked_Articles)hmSQrdInf.filter(ele=> ele._2.blockArt)
      else if(params.articleList == RootAppConstants.Unblocked_Articles)hmSQrdInf.filter(ele=> !ele._2.blockArt)
      else hmSQrdInf
    } catch {
      case sqlE: SQLException => {
        log.error("  unable to run getSqBlockdArt due to sql exception", sqlE)
      }
      case e: Throwable => {
        log.error(" failed to run getSqBlockdArt ", e)
      }
    } finally {
      /* do finally operations */
       if(rs!=null)rs.close()
       if(prst!=null)prst.close()
       if(prstIns!=null)prstIns.close()
    } //end of finally 
    hmSQrdArtInf
  } //end of getSqBlockdArt

  /*
   * set  IBC article Status Info: UFM-449
   */
  def setIBCArtValue(params: StoreQtySelectedFilterEntity, hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity], con: Connection) = {
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI_SUPP (art_nr,var ,gebi_nr, hier_lfd) values( ?,?,?,? )")
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      hmSQrdInf.foreach(ele => {
        prstIns.setInt(1, ele._2.artNr)
        prstIns.setInt(2, ele._2.varNr)
        prstIns.setInt(3, ele._2.gebiNr)
        prstIns.setInt(4, params.storeHierLfd.toInt)
        prstIns.addBatch()
      }) //end of foreach
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI 

      /**Setting the blocked articles(IBC) Status and modified date*/
      prst = con.prepareStatement(ibcArtQry)
      rs = prst.executeQuery()
      while (rs.next) {
        val artId = ArtVarGeb(rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr"))
        val ibc_value = rs.getInt("ibc_kz")
        val ibc_dat = DateUtil.toUtilDate(rs.getDate("ibc_dat"))
        val currentDate = new Date()

        hmSQrdInf.contains(artId) match {
          case true => {
            ibc_value match {
              case 1 => hmSQrdInf.get(artId).get.setIBCArt_=(true)
              case _ => hmSQrdInf.get(artId).get.setIBCArt_=(false)
            }

            hmSQrdInf.get(artId).get.setIBCtdy_=(!DateUtil.isSameDay(currentDate,ibc_dat))
          }
          case _ =>
          /** article not found*/
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("setIBCArtValue Failed: ", sqlE)
      }
      case e: Throwable => {
        log.error(" failed to run setIBCArtValue ", e)
      }
    }  finally {
      /* do finally operations */
       if(rs!=null)rs.close()
       if(prst!=null)prst.close()
       if(prstIns!=null)prstIns.close()
    } //end of finally 
  }//end of setIBCArtValue
  
   /*To get ASSTCODE on Assortment Level */
  def getAsstCodeValues(): HashMap[Int, (String,String)] = {
    var con:Connection = null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var eksgAsst_code = new HashMap[Int, (String,String)]()
    try {
      con=RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(" select eksg,MAND_CODE,NVL(MAND_TYPE,'ASSCD') MAND_TYPE from zb_eksg_xd")
       rs = pstmt.executeQuery()
      while (rs.next()) {
        var eksg = rs.getInt("eksg")
        var asst_Code = rs.getString("MAND_CODE")
        var mandType = rs.getString("MAND_TYPE")
        eksgAsst_code += (eksg -> (asst_Code,mandType))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getAsstCodeValues() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getAsstCodeValues() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    eksgAsst_code
  }// getASSCode
  
  
 
  
  //SQl QUERIES //

  val AssortmentsOfFinStatusInImport = """select projekt_xd_id project_id, hier_lfd, eksg puar,best_ende_zeit cutoff from zb_t_markt_best_temp_xd where
bestell_dat=trunc(sysdate) and status='FIN'  and eksg=? and hier_lfd=? and best_ende_zeit=? and projekt_xd_id is not null"""

  val AssortmentsofSametime = """select distinct  pro.projekt_xd_id as project_id,  ek.eksg,  nvl(pro.cot1,eksg.best_ende_zeit1) as cot1, 
 nvl(pro.cot2,eksg.best_ende_zeit2) as cot2  
 From  
   zb_eksg_best_ende_xd eksg 
   ,zb_projekte_xd  pro 
   ,zb_t_liefertage lief 
   ,zb_eksg_xd  ek 
  ,zb_bestellung b 
where lief.projekt_xd_id=pro.projekt_xd_id 
  and pro.projekt_xd_id  = b.projekt_xd_id 
  and eksg.eksg_xd_id=pro.eksg_xd_id 
  and ek.eksg =?
  and trunc(sysdate) = trunc(bestell_dat)
  and nvl(pro.cot1,eksg.best_ende_zeit1)=? union all select distinct 
 pro.projekt_xd_id, 
 ek.eksg,
  nvl(pro.cot1,eksg.best_ende_zeit1) as cot1, 
 nvl(pro.cot2,eksg.best_ende_zeit2) as cot2  
 From  
   zb_eksg_best_ende_xd eksg 
   ,zb_projekte_xd  pro 
   ,zb_t_liefertage lief 
   ,zb_eksg_xd  ek 
  ,zb_bestellung b 
where lief.projekt_xd_id=pro.projekt_xd_id 
  and pro.projekt_xd_id  = b.projekt_xd_id 
  and eksg.eksg_xd_id=pro.eksg_xd_id 
  and ek.eksg =?
  and trunc(sysdate) = trunc(bestell_dat)
  and nvl(pro.cot2,eksg.best_ende_zeit2)=?"""

  /*
  * Query to get the VA
  */
  val vaQry = """
		   	select UC4_VERP_ART  as va
			 from  MA_GEBI_LOG_DAT
			 where 1=1 
			 and trunc( ?) between trunc( gueltig_ab) and trunc( gueltig_bis) 
			 and art_nr = ?
			 and gebi_nr = ?
 	  """
  
   /*Query to get expiry dates*/
  val qryForExpiryDates = """
    	        select 
							MIHA_DAUER as expirydates
							from ma_var_log_dat mv 
	  					    where 1=1
							and trunc(?) between trunc(mv.gueltig_ab) and trunc(mv.gueltig_bis)
							and art_nr =   ?
							and var    =   ?
    """
  
 /*
  * Query to get the IBC Status and Modified Date
  */
  val ibcArtQry = """
    select t.*, nvl(pa.ibc_kz,0) ibc_kz, nvl(trunc(pa.letz_aend_dat_ibc),trunc(sysdate-1)) ibc_dat
    from ZB_TEMP_ARTVARGEBI_SUPP t,
         zb_projektartikel_xd pa
     where 1 = 1
     and t.art_nr = pa.art_nr
     and t.var = pa.var
     and t.gebi_nr = pa.gebi_nr
     and trunc(sysdate) between trunc(pa.gueltig_ab) and trunc(pa.gueltig_bis)
         """
  
  /*
  * Query to get the hier lfd
  */
  val hierLfdAndSaleLineNrQry = """
                        select  rv.hier_lfd as hierLfd
	  						   ,rv.vl       as salesLineNr
                         from zb_vl zv ,rt_vl2 rv
                        where 1               = 1  
	  					  and zv.hier_lfd= rv.hier_lfd
                          and rv.kz_wws != 899
                          and zv.kz_aktiv = 1 and zv.sub_in_hier_lfd is null 
                          and trunc (?) between trunc(rv.gueltig_ab) and trunc(rv .gueltig_bis) 
                          and ROWNUM < 2 
	  			"""

  /*
  * Query to get the gebiQty,salesBdl and buyingBdl
  */
  val artBdlInfoQry = """
				select 
				 gebi as buyingBdlQty
				from ma_gebinde
				where 1 =1 
				and  art_nr = ?
  				and gebi_nr = ?

 
	  			"""

  /*
  * Query to get margin 
  */

  val marginQryOld = """
		
			        select           m.art_nr     as artNr
                        ,m.var        as varNr
                        ,m.ek_gebi_nr as gebiNr
                        ,m.lief_nr    as dcNr
                        ,m.hier_lfd   as HierLfd
                        ,m.spanne     as margin
                    from ma_nww_hier_kalk_dat   m
                        ,ZB_TEMP_ARTVARGEBI  t
                    where 1 = 1
                    and trunc(?) between trunc(m.gueltig_ab) and trunc(m.gueltig_bis)
                    and m.art_nr     = t.art_nr
                    and m.var        = t.var
                    and m.ek_gebi_nr = t.gebi_nr
		    		
	  			"""

  /*
  * Query to get margin 
  */

  val marginQry = """
		
					select  
						m.spanne as margin
					from ma_nww_hier_kalk_dat   m
					where 1 = 1
					and trunc(?) between trunc(m.gueltig_ab) and trunc(m.gueltig_bis)
					and m.art_nr     = ?
					and m.var        = ?
					and m.ek_gebi_nr = ?
    				and m.vk_gebi_nr = ?
					and m.lief_nr    = ? 				
    				and m.hier_lfd   = ?
		    		
	  			"""

  /*
  * Query to get margin count
  */
  val marginCntQry = """
		
					select  
					count(*) as cnt 
					from ma_nww_hier_kalk_dat   m
					where 1 = 1
					and trunc(sysdate) between trunc(m.gueltig_ab) and trunc(m.gueltig_bis)
					and m.art_nr     = ?
					and m.var        = ?
					and m.ek_gebi_nr = ?
		    		and m.lief_nr    = ? 
					and m.hier_lfd   = ?
    """

  /*
  * Query to get the sell price 
  */
  val sellPriceQry = """
					select nww_vk_preis as sellPrice
					from MA_NWW_HIER_VAR_VK_GEBI_DAT  mn
					where 1 = 1
					and mn.art_nr     = ?
					and mn.var        = ?
					and mn.gebi_nr = ?
					and mn.hier_lfd   = ?
  					and trunc(?) between trunc(mn.gueltig_ab) and trunc(mn.gueltig_bis)    
	  			"""

  /*
  * Query to get tax inforamtion
  */
  val taxClassQry = """
								select 
								 med.u03_hkl as taxClass
								 ,rh.hkl_bez as hklBez
								from 
								 ma_erg_dat med 
								,rt_hkl rh 
								where  1 =1 
								and  med.u03_hkl= rh.hkl
								and trunc(?) between trunc(med.gueltig_ab ) and trunc( med.gueltig_bis)
								and trunc(?) between trunc(rh.gueltig_ab ) and trunc( rh.gueltig_bis)
								and art_nr =    ?	  			
    """

  /*
  * Query to get split allowed at store level
  */
  val isSplitAllowedQry = """
							    select rb.kz_liefersplit  as kz_liefersplit 
								from zb_rt_bkz2_view rb
								where 1=1
								and trunc(?) between trunc(rb.gueltig_ab) and trunc(rb.gueltig_bis)
								and hier_lfd   = ?
  			
    """

  /*
  * Query to get promotion allowed at store level for the  next 14 days
  */
  val isPromoAllowedQry = """
								select count(*) as cnt from nb_werb_art_vk_preis_bkz_view stpromo, nb_werbungen promo
								where 1 = 1
   	                                 and (     ( trunc(zeitr_von)  >= trunc(?) 	and   trunc(zeitr_von)  <= trunc( ? + 14) ) 
    										OR ( trunc(?) between trunc(zeitr_von) and trunc(zeitr_bis)  )
  										  ) 						    
								and art_nr       =  ?
								and var          =  ?
								and gebi_nr      =  ?
								and promo.werb_id = stpromo.werb_id
                and promo.kz_abwicklung not in (0,2)
								and hier_lfd_bkz =  ?
								  			
    """

  /*
  * Query to get promotion allowed at store level
  */
  /* val promoQry ="""
						select   nw.werb_id as promoId
						        ,nwz.zeitr_von as validFrom
						        ,nwz.zeitr_bis as validTo 
    						    ,nwa.vk_preis_eur as promoPrice
						from  
						nb_werb_zeitraeume  nwz
						,nb_werbungen nw
						,nb_werb_artikel nwa 
						where 1          =   1 
						and nwz.zeitr_id = nw.zeitr_id
						and nw.werb_id   = nwa.werb_id
    					--and trunc(sysdate) between trunc(nwz.zeitr_von) and trunc(nwz.zeitr_bis)
						and nwa.art_nr   = ?
						and nwa.var      = ?
						and nwa.gebi_nr  = ?
                        and nwz.hier_lfd  =?
    					order by nwz.zeitr_bis desc 
								  			
    """ */
  /*
  * Query to get maximum splits at article level
  */
  val maxSplitAtArtLevelQry = """
    						select 
							nvl(anz_teil_lief,0) as maxSplit
							from ma_var_log_dat mv 
	  					    where 1=1
							and trunc(?) between trunc(mv.gueltig_ab) and trunc(mv.gueltig_bis)
							and art_nr =   ?
							and var    =   ?
  			
    """

  /*
   * groupByclass to get the today's delday  and future day 's order qty  
   */

  val groupByClass = """
            									group by   zpa.art_nr   ,
                                               zpa.var     ,
                                               zpa.gebi_nr
   					"""

  val todayDelDayOrdQty = " and b.liefer_dat = trunc(?) "

  val futureDelDayOrdQty = " and b.liefer_dat > trunc(?) "

  /*
   * query to get today as delday total order qty and future delivery day order qty  
   */

  val totalOrdQtyQuery = """
           						SELECT
                                   zpa.art_nr        as artNr
                                  ,zpa.var           as varnr
                                  ,zpa.gebi_nr       as gebiNr
                                  ,nvl(sum(b.soll_menge + b.soll_menge_2 + b.soll_menge_3 + b.soll_menge_4),0)  as totalOrdQty
                                  FROM
                                    zb_t_markt_best_temp_xd a
                                    ,zb_t_markt_best_temp_art_xd b
                                    ,zb_projektartikel_xd zpa
                                    ,zb_temp_artvargebi  t
                                  where
                                    a.markt_best_temp_xd_id    = b.markt_best_temp_xd_id
                                    and b.projektartikel_xd_id = zpa.projektartikel_xd_id
                                    and a.status               = ?
                                    and zpa.art_nr                = t.art_nr
                                    and zpa.var                = t.var
                                    and zpa.gebi_nr            = t.gebi_nr
                                    and a.hier_lfd             = ?      
   
   					"""

  /*
  * Query to get already orders article information
  */
  val sqExisstingOrdQry = """
				
							    SELECT
							            zpa.art_nr  as  artNr ,
							            zpa.var     as  varNr,
							            zpa.gebi_nr as  gebiNr,
							            b.soll_menge as ordQty ,
							            b.soll_menge_2 as ordQty2,
							            b.soll_menge_3 as ordQty3,
							            b.soll_menge_4 as ordQty4,
							            b.projektartikel_xd_id  as projArtId,
							            b.vk_menge   as vkMenge,
							            b.vk_gebi_nr as vkGegiNr,
							           -- decode(b.markt_bestell_pos,0,1,b.markt_bestell_pos) as  storeOrdPos,
                         				1 as  storeOrdPos,
                					    a.best_ende_zeit     as  cutOffTime,
                					    b.liefer_dat         as delDay,
    									b.kommentar as comments,
    									a.status 	 as ordStatus,
    									a.markt_best_temp_xd_id as parentId,
    									b.markt_bestell_nr
							      FROM
							        zb_t_markt_best_temp_xd a
							        ,zb_t_markt_best_temp_art_xd b
							        ,zb_projektartikel_xd zpa
    								,zb_temp_artvargebi  t
    						      where
							        a.markt_best_temp_xd_id    = b.markt_best_temp_xd_id
							        and b.projektartikel_xd_id = zpa.projektartikel_xd_id
							       
                					and zpa.art_nr             = t.art_nr
                                    and zpa.var                = t.var
                                    and zpa.gebi_nr            = t.gebi_nr  
    """

  /*
  * Query to get  orders article information
  */
  val sqArtQry = """
				        select 
                        distinct
      					           a.projekt_xd_id        as projId
     					          ,   a.projektartikel_xd_id as projectArtId
                        ,    a.projekt_vl_xd_id  as projectVlId
                        ,   a.art_nr     as artNr
                        ,   a.var        as varNr
                        ,   a.gebi_nr as gebiNr
                        ,   a.lief_nr    as dcNr 
                        ,   a.erste_zweite_lief_kz
                        ,   a.liefer_dat 
                        ,   a.BESTELL_TYP
    
                        from 
                         ZB_TEMP_UFM_ART_DC a
                        ,zb_temp_artvargebi zta
                        where 1              = 1 
                        
                        and  a.art_nr     = zta.art_nr
                        and  a.var        = zta.var
                        and  a.gebi_nr = zta.gebi_nr
					"""
  
    
  /*
  * Query to get  blocked article information
  */
  val sqBlockdArtQry = """
    select t.*
  from ZB_TEMP_ARTVARGEBI_SUPP t
   where 1 = 1
   and exists( select 1 
                 from zb_blocked_articles b
                where 1 = 1
                  and t.hier_lfd = b.hier_lfd
                  and t.art_nr = b.art_nr
                  and t.var = b.var
                  and t.gebi_nr = b.gebi_nr)
      """
   /*
  * Query to get  Unblocked article information
  */
  val sqUnblockdArtQry = """
   select t.*
  from ZB_TEMP_ARTVARGEBI_SUPP t
where 1 = 1
   and not exists( select 1 
                     from zb_blocked_articles b
                    where 1 = 1
                      and t.hier_lfd = b.hier_lfd
                      and t.art_nr = b.art_nr
                      and t.var = b.var
                      and t.gebi_nr = b.gebi_nr)
  """
   /*
  * Query to save blocked article information
  */
   val saveBlockdArtQuery = """
  insert into zb_blocked_articles (ART_NR,VAR,GEBI_NR,HIER_LFD,ERST_PERS_NR,ERST_DAT,AEND_PERS_NR,LETZ_AEND_DAT)
  values  (?,?,?,?,?,?,?,?)
  
  """
   
    /*
  * Query to delete blocked article information
  */
   val delArtQry = """delete  zb_blocked_articles where art_nr =? and var= ? and gebi_nr =? and hier_lfd =? """
   


  /*after OS adapation is done need to enable this query*/
  val sqArtQryForOSAdaptation = """
						select 
                            mnad.art_nr     as artNr
                        ,   mnad.var        as varNr
                        ,   mnad.ek_gebi_nr as gebiNr
                        ,   mnad.lief_nr    as dcNr 

						,wx.lieferzeit1 as lt1
						,wx.lieferzeit2 as lt2
						,wx.kz_bestelltag_mo  as delDayMO
						,wx.kz_bestelltag_di  as delDayDi
						,wx.kz_bestelltag_mi  as delDayMI
						,wx.kz_bestelltag_do  as delDayDO
						,wx.kz_bestelltag_fr  as delDayFR
						,wx.kz_bestelltag_sa  as delDaySA
						,wx.kz_bestelltag_so  as delDaySO
    
						,wx.kz_zweite_lief_mo as secDelDayMO
						,wx.kz_zweite_lief_di as secDelDayDI
						,wx.kz_zweite_lief_mi as secDelDayMI
						,wx.kz_zweite_lief_do as secDelDayDO
						,wx.kz_zweite_lief_fr as secDelDayFR
						,wx.kz_zweite_lief_sa as secDelDaySA
						,wx.kz_zweite_lief_so as secDelDaySO
						
						,wx.lieferzeit1_mo    as lt1MO
						,wx.lieferzeit1_di    as lt1DI
						,wx.lieferzeit1_mi    as lt1MI
						,wx.lieferzeit1_do    as lt1DO
						,wx.lieferzeit1_fr    as lt1FR
						,wx.lieferzeit1_sa    as lt1SA
						,wx.lieferzeit1_so    as lt1SO
						
						,wx.lieferzeit2_mo    as lt2MO
						,wx.lieferzeit2_di    as lt2DI
						,wx.lieferzeit2_mi    as lt2MI
						,wx.lieferzeit2_do    as lt2DO
						,wx.lieferzeit2_fr    as lt2FR
						,wx.lieferzeit2_sa    as lt2SA
						,wx.lieferzeit2_so    as lt2SO
    
                        from 
                         zb_bestellung  zb
                        ,zb_bkz_verteilung zbv                      
                        ,zb_projektartikel_xd  zpa
                        ,zb_projekte_vl_xd zpv
                        ,zb_vl zv
                        ,zb_projekte_xd zp
                        ,zb_eksg_xd ze

                        ,zb_best_schema_grp_xd  gr
                        ,zb_best_schema_xd  bs
                        ,zb_best_schema_hier_lief_wo_xd wx
                        ,zb_best_schema_artikel_xd bsa 

    
                        ,ma_nww_aufl_dat mnad
                        ,zb_temp_artvargebi zta
                        
                        where 1              = 1 
                        and  zb.tid          = zbv.tid
                        and  mnad.art_nr     = zta.art_nr
                        and  mnad.var        = zta.var
                        and  mnad.ek_gebi_nr = zta.gebi_nr
                        
                        and  mnad.art_nr     = zpa.art_nr
                        and  mnad.var        = zpa.var
                        and  mnad.ek_gebi_nr = zpa.gebi_nr
                        and  mnad.sperr_stat = 0
                        and  zp.status       = 'IWO'
                        and  mnad.hier_lfd   = zb.hier_lfd
                        
                        and  trunc(sysdate) between trunc(mnad.gueltig_ab) and trunc(mnad.gueltig_bis)
                        and  trunc(sysdate) between trunc(zpa.gueltig_ab) and trunc(zpa.gueltig_bis)
                        and  zbv.projektartikel_xd_id   = zpa.projektartikel_xd_id
                        and  zb.projekt_vl_xd_id        = zpv.projekt_vl_xd_id
                        and  zpv.vl_id                  = zv.vl_id
                        and  zpa.projekt_xd_id          = zp.projekt_xd_id
                        and  zp.eksg_xd_id              = ze.eksg_xd_id
                        and  ze.eksg_xd_id              = gr.eksg_xd_id
                        and  gr.best_schema_grp_xd_id   = bs.best_schema_grp_xd_id
                        and  wx.best_schema_xd_id       = bs.best_schema_xd_id
                        and  wx.hier_lfd                = zb.hier_lfd
                        and  bsa.best_schema_xd_id      = bs.best_schema_xd_id
                        and  bsa.art_nr                 = zpa.art_nr
                        and  bsa.var                    = zpa.var
                        and  bsa.gebi_nr                = zpa.gebi_nr    
    
                       -- and  trunc(zb.bestell_dat)      = trunc(sysdate)
                       -- and zb.hier_lfd               = 6614       -- store hier lfd 
                       -- and zv.hier_lfd               = 4711       -- SL hier lfd 
                       -- and (zb.bestell_typ in (? , ?)) 
                       -- and ze.eksg                   = 118
                       -- and mnad.lief_nr              = 51500     
                       -- and mnad.art_nr               = 460864
					"""

  /*get the lead times information from  zb_best_schema_hier_lief_wo_xd table */
  val leadTimeInfoQuery = """
            			select           
    					 wx.lieferzeit1 as lt1
                        ,wx.lieferzeit2 as lt2
                        ,wx.kz_bestelltag_mo  as od1Mo
                        ,wx.kz_bestelltag_di  as od1Di
                        ,wx.kz_bestelltag_mi  as od1Mi
                        ,wx.kz_bestelltag_do  as od1Do
                        ,wx.kz_bestelltag_fr  as od1Fr
                        ,wx.kz_bestelltag_sa  as od1Sa
                        ,wx.kz_bestelltag_so  as od1So
    
                        ,wx.kz_zweite_lief_mo as od2Mo
                        ,wx.kz_zweite_lief_di as od2Di
                        ,wx.kz_zweite_lief_mi as od2Mi
                        ,wx.kz_zweite_lief_do as od2Do
                        ,wx.kz_zweite_lief_fr as od2Fr
                        ,wx.kz_zweite_lief_sa as od2Sa
                        ,wx.kz_zweite_lief_so as od2So

    					,wx.lieferzeit1_mo    as lt1Mo
						,wx.lieferzeit1_di    as lt1Di
						,wx.lieferzeit1_mi    as lt1Mi
						,wx.lieferzeit1_do    as lt1Do
						,wx.lieferzeit1_fr    as lt1Fr
						,wx.lieferzeit1_sa    as lt1Sa
						,wx.lieferzeit1_so    as lt1So
						
						,wx.lieferzeit2_mo    as lt2Mo
						,wx.lieferzeit2_di    as lt2Di
						,wx.lieferzeit2_mi    as lt2Mi
						,wx.lieferzeit2_do    as lt2Do
						,wx.lieferzeit2_fr    as lt2Fr
						,wx.lieferzeit2_sa    as lt2Sa
						,wx.lieferzeit2_so    as lt2So
    
    
    
                        from 
                         zb_best_schema_grp_xd  gr
                        ,zb_best_schema_xd  bs
                        ,zb_best_schema_hier_lief_wo_xd wx
                        ,zb_best_schema_artikel_xd bsa 
                        
                        where 1              = 1 
                        and  gr.best_schema_grp_xd_id   = bs.best_schema_grp_xd_id
                        and  wx.best_schema_xd_id       = bs.best_schema_xd_id
                        and  bsa.best_schema_xd_id      = bs.best_schema_xd_id
                        and  bsa.art_nr                 = ?
                        and  bsa.var                    = ?
                        and  bsa.gebi_nr                = ?   
                        and  wx.hier_lfd                = ?
  						and  trunc(?) between trunc(bs.gueltig_ab) and trunc(bs.gueltig_bis)
  						and  trunc(?) between trunc(bsa.gueltig_ab) and trunc(bsa.gueltig_bis)    
    
    
    
    """

  /*get the lead times information count from  zb_best_schema_hier_lief_wo_xd table */
  val leadTimeInfoQueryCnt = """
            			select        count(*) as cnt
    
    
    
                        from 
                         zb_best_schema_grp_xd  gr
                        ,zb_best_schema_xd  bs
                        ,zb_best_schema_hier_lief_wo_xd wx
                        ,zb_best_schema_artikel_xd bsa 
                        
                        where 1              = 1 
                        and  gr.best_schema_grp_xd_id   = bs.best_schema_grp_xd_id
                        and  wx.best_schema_xd_id       = bs.best_schema_xd_id
                        and  bsa.best_schema_xd_id      = bs.best_schema_xd_id
  						and  trunc(sysdate) between trunc(bs.gueltig_ab) and trunc(bs.gueltig_bis)
  						and  trunc(sysdate) between trunc(bsa.gueltig_ab) and trunc(bsa.gueltig_bis)    
                        and  bsa.art_nr                 = ?
                        and  bsa.var                    = ?
                        and  bsa.gebi_nr                = ?   
                        and  wx.hier_lfd                = ?
    
    
    """

  val openStockQuery = """
     
   							select  
                             naba.art_nr as artNr
                            ,naba.var as varNr
                            ,naba.ek_gebi_nr as ekGebiNr
                            ,naba.vk_gebi_nr as vkGebiNr
                            ,naba.bestand_art_sl as bestandArtSl
                            ,NVL(naba.menge_stk, 0) as openStock 
                            from  
                             NW_ART_BESTAND_AKT naba 
                            ,ZB_TEMP_ARTVARGEBI  t
                            where 1             = 1 
                            and naba.bkz_grp    =  ( 
                                                     SELECT  bkz_grp
                                                      FROM  nw_t_hier_gruppe
                                                     WHERE 1=1 
                                                      AND whoami    =(SELECT inhalt_number
                                                                        FROM nw_t_param_wert
                                                                       WHERE name = ?
                                                                         AND id   = ?
                                                                       )
                                                       AND  hier_lfd  =        ?
                                                       AND  trunc(?)  BETWEEN  trunc(gueltig_ab)       AND  trunc(gueltig_bis)
     												   AND rownum =1
                            )
                            
                            
                            
                            and naba.bestand_art_sl in ( ?,?,? )      
                            and naba.art_nr     = t.art_nr
                            and naba.var        = t.var
                            and naba.ek_gebi_nr = t.gebi_nr
     """

  
  def releasedQuery1(proIds: String) = """
                                  SELECT 
                                  par.projekt_xd_id proid,count(*)  as cnt
                                  FROM
                                     zb_t_markt_best_temp_xd par
                                    ,zb_t_markt_best_temp_art_xd chi
                                  where  1                     = 1
                                    and par.markt_best_temp_xd_id    = chi.markt_best_temp_xd_id
                                    and par.status               in (?,?,?)
                                    and trunc(par.bestell_dat)   = trunc(?)
                                    and par.best_ende_zeit       = ?
                                    and par.hier_lfd             = ?
                                    and par.projekt_xd_id in (""" + proIds + """)
    								and par.eksg				 = ?
                    group by par.projekt_xd_id
    
  						"""

  val releasedTime = """
                                  SELECT 
                                  max(par.letz_aend_dat) as lastTime
                                  FROM
                                     zb_t_markt_best_temp_xd par
                                    ,zb_t_markt_best_temp_art_xd chi
                                  where  1                     = 1
                                    and par.markt_best_temp_xd_id    = chi.markt_best_temp_xd_id
                                    and par.status               in (?,?,?)
                                    and trunc(par.bestell_dat)   = trunc(?)
                                    and par.best_ende_zeit       = ?
                                    and par.hier_lfd             = ?
    								and par.eksg				 = ?
    
  						"""

  def releasedQuery2(proIds: String) = """
                                  SELECT 
                                  par.projekt_xd_id proid, count(*)  as cnt
                                  FROM
                                     zb_t_markt_best_temp_xd par
                                    ,zb_t_markt_best_temp_art_xd chi
                                  where  1                     = 1
                                    and par.markt_best_temp_xd_id    = chi.markt_best_temp_xd_id
                                    and par.status               in (?,?,?)
                                    and trunc(par.bestell_dat)   = trunc(?)
                                    and par.best_ende_zeit       = ?
                                    and par.hier_lfd             = ?
                                    and par.projekt_xd_id in (""" + proIds + """)
    								and par.eksg				 = ?
                    group by par.projekt_xd_id
    
  						"""

  val qry4ProcurementCode_7 = """
				select 
				beschaf_kz as beschaf_kz
				from ma_nww_hier_var_geb_lief_dt mn 
				where 1=1
				 and  trunc(?) between trunc(mn.gueltig_ab) and trunc(mn.gueltig_bis) 
				 and art_nr   = ?
				 and var      = ?
				 and gebi_nr  = ?
				 and lief_nr  = ?
      			 and hier_lfd = ?
      
      """

  
  val qry4PreparedArtInfo = """
select  projId
                        ,   hier_lfd
                        ,   projectArtId
                        ,   artNr
                        ,   varNr
                        ,   gebiNr
                        ,   dcNr
                        ,   erste_zweite_lief_kz
                        ,   liefer_dat
                        ,   BESTELL_TYP
                        ,   ORDNO
                        ,  ordQty
                        ,ordstatus
                        ,SKU
                        ,mandatCode
                        ,ur6_srt  as ass_code from  ( 
select distinct  a.projekt_xd_id  as projId
                        ,   a.hier_lfd
                        ,   a.projektartikel_xd_id as projectArtId
                        ,   a.art_nr     as artNr
                        ,   a.var        as varNr
                        ,   a.gebi_nr as gebiNr
                        ,   a.lief_nr    as dcNr
                        ,   a.erste_zweite_lief_kz
                        ,   a.liefer_dat
                        ,   a.BESTELL_TYP
                        , a.ORDNO
                        , a.ordQty
                        ,a.ordstatus
                        ,a.SKU
                        ,a.mandatCode
                        ,ac.ur6_srt 
                       ,rank () OVER  (PARTITION BY ac.art_nr,a.var,a.gebi_nr ORDER BY (CASE
                        WHEN ac.hier_lfd = a.hier_lfd
                           THEN    1
                        WHEN ac.hier_lfd = (select hier_lfd from  zb_vl where kz_aktiv=1 and sub_in_hier_lfd is null)
                           THEN  2
                        when  ac.hier_lfd =0 then  3
                     END
                    )    )  rn
                          from  ( 
                  select distinct
                            zpa.projekt_xd_id        
                        ,   zpa.projektartikel_xd_id 
                        ,zb.hier_lfd
                        ,   zpa.art_nr     
                        ,   zpa.var        
                        ,   zpa.gebi_nr 
                        ,   zb.lager_lief_nr LIEF_NR
                        ,   zb.erste_zweite_lief_kz
                        ,   zb.liefer_dat
                        ,   zp.KZ_SORTIMENT_TYP
                        ,   zb.bestell_typ
                        , 0 AS ORDNO
                        , 0 as ordQty
                        ,'NEW'  as ordstatus
                        , zbv.VK_SKU_GEBI_NR as SKU
                         ,ze.mand_code mandatCode
                                             
                        from 
                         zb_bestellung  zb
                        ,zb_bkz_verteilung zbv                      
                        ,zb_projektartikel_xd  zpa
                        ,zb_projekte_vl_xd zpv
                        ,zb_vl zv
                        ,zb_projekte_xd zp
                        ,zb_eksg_xd ze
                                              where 1              = 1 
                        and  zb.tid          = zbv.tid
                        and  trunc(zb.liefer_dat) > trunc(?)
                        and  zbv.projektartikel_xd_id   = zpa.projektartikel_xd_id
                        and  zb.projekt_vl_xd_id        = zpv.projekt_vl_xd_id
                        and  zpv.vl_id                  = zv.vl_id
                        and  zpa.projekt_xd_id          = zp.projekt_xd_id
                        and  zp.eksg_xd_id              = ze.eksg_xd_id
                        and  zp.status       = ?     
                        and  trunc(?) between trunc(zpa.gueltig_ab) and trunc(zpa.gueltig_bis)
                        and zb.bestell_typ in ('BBST', 'STAS') 
                        
  """
  
  val qry4ACLPreparedArnfo = """
    
    select  projId
                        ,   hier_lfd
                        ,   projectArtId
                        ,   artNr
                        ,   varNr
                        ,   gebiNr
                        ,   dcNr
                        ,   erste_zweite_lief_kz
                        ,   liefer_dat
                        ,   BESTELL_TYP
                        ,   ORDNO
                        ,  ordQty
                        ,ordstatus
                        ,SKU
                        ,mandatCode
                        , art_klasse_dispo  as ass_code from  ( 
select distinct  a.projekt_xd_id  as projId
                        ,   a.hier_lfd
                        ,   a.projektartikel_xd_id as projectArtId
                        ,   a.art_nr     as artNr
                        ,   a.var        as varNr
                        ,   a.gebi_nr as gebiNr
                        ,   a.lief_nr    as dcNr
                        ,   a.erste_zweite_lief_kz
                        ,   a.liefer_dat
                        ,   a.BESTELL_TYP
                        , a.ORDNO
                        , a.ordQty
                        ,a.ordstatus
                        ,a.SKU
                        ,a.mandatCode
                        ,ac.art_klasse_dispo 
                       ,rank () OVER  (PARTITION BY ac.art_nr,a.var,a.gebi_nr ORDER BY (CASE
                        WHEN ac.hier_lfd = a.hier_lfd
                           THEN    1
                        WHEN ac.hier_lfd = (select hier_lfd from  zb_vl where kz_aktiv=1 and sub_in_hier_lfd is null)
                           THEN  2
                        when  ac.hier_lfd =0 then  3
                     END
                    )    )  rn
                          from  ( 
                  select distinct
                            zpa.projekt_xd_id        
                        ,   zpa.projektartikel_xd_id 
                        ,zb.hier_lfd
                        ,   zpa.art_nr     
                        ,   zpa.var        
                        ,   zpa.gebi_nr 
                        ,   zb.lager_lief_nr LIEF_NR
                        ,   zb.erste_zweite_lief_kz
                        ,   zb.liefer_dat
                        ,   zp.KZ_SORTIMENT_TYP
                        ,   zb.bestell_typ
                        , 0 AS ORDNO
                        , 0 as ordQty
                        ,'NEW'  as ordstatus
                        , zbv.VK_SKU_GEBI_NR as SKU
                         ,ze.mand_code mandatCode
                                             
                        from 
                         zb_bestellung  zb
                        ,zb_bkz_verteilung zbv                      
                        ,zb_projektartikel_xd  zpa
                        ,zb_projekte_vl_xd zpv
                        ,zb_vl zv
                        ,zb_projekte_xd zp
                        ,zb_eksg_xd ze
                                              where 1              = 1 
                        and  zb.tid          = zbv.tid
                        and  trunc(zb.liefer_dat) != trunc(?)
                        and  zbv.projektartikel_xd_id   = zpa.projektartikel_xd_id
                       and  zb.projekt_vl_xd_id        = zpv.projekt_vl_xd_id
                        and  zpv.vl_id                  = zv.vl_id
                        and  zpa.projekt_xd_id          = zp.projekt_xd_id
                        and  zp.eksg_xd_id              = ze.eksg_xd_id
                        and  zp.status       = ?     
                        and  trunc(?) between trunc(zpa.gueltig_ab) and trunc(zpa.gueltig_bis)
                        and zb.bestell_typ in ('BBST', 'STAS') 

    
    """
  
  val qry4ACLDSD = """
    
     UNION   
   
   select distinct
                  ZB.PROJEKT_XD_ID 
                  ,zlb.PROJEKTARTIKEL_XD_ID
                  ,zb.hier_lfd
                  ,ZLB. ART_NR
                  ,ZLB.VAR
                  ,ZLB.GEBI_NR
                  ,ZB.LIEF_NR
                  ,zb.erste_zweite_lief_kz
                  ,liefer_dat
                  ,4 as KZ_SORTIMENT_TYP
                  ,zb.bestell_typ
                  ,zb.BESTELL_NR AS ORDNO
                  ,zlb.soll_menge as ordQty
                  ,zb.bestell_status as ordstatus
                  ,ZLB.VK_SKU_GEBI_NR as SKU
                  ,ze.mand_code mandatCode
            from 
               zb_bestellung  zb
              ,zb_lief_bestellung zlb  
              ,zb_eksg_xd ze
               
            WHERE 1               = 1 
            AND   zb.tid          = zlb.tid         
              AND ZB.EKSG_XD_ID = ?
              AND ZB.HIER_LFD = ?
              AND ZB.BESTELL_TYP  = 'DSD' 
              AND trunc(ZB.BESTELL_DAT) = trunc(?) 
              and  zb.eksg_xd_id              = ze.eksg_xd_id
              AND  ZB.PROJEKT_XD_ID  is NOT NULL) a,ma_nww_hier_art_kl_dat ac
             where 1=1
               and  TRUNC (SYSDATE) BETWEEN ac.gueltig_ab AND ac.gueltig_bis   
                and ac.art_nr=a.art_nr
                and ac.var=a.var
                and ac.gebi_nr=a.gebi_nr
                and ac.lief_nr=a.lief_nr
                and ( ac.hier_lfd = ?
                  or ac.hier_lfd = (select hier_lfd from zb_vl where kz_aktiv=1 and sub_in_hier_lfd is null)
                  or ac.hier_lfd = 0
                )
               )x
               where 1=1
               and x.rn=1
    
    """
  
  val qry4DSD = """  
   
 UNION   
   
   select distinct
                  ZB.PROJEKT_XD_ID 
                  ,zlb.PROJEKTARTIKEL_XD_ID
                  ,zb.hier_lfd
                  ,ZLB. ART_NR
                  ,ZLB.VAR
                  ,ZLB.GEBI_NR
                  ,ZB.LIEF_NR
                  ,zb.erste_zweite_lief_kz
                  ,liefer_dat
                  ,4 as KZ_SORTIMENT_TYP
                  ,zb.bestell_typ
                  ,zb.BESTELL_NR AS ORDNO
                  ,zlb.soll_menge as ordQty
                  ,zb.bestell_status as ordstatus
                  ,ZLB.VK_SKU_GEBI_NR as SKU
                  ,ze.mand_code mandatCode
            from 
               zb_bestellung  zb
              ,zb_lief_bestellung zlb  
              ,zb_eksg_xd ze
               
            WHERE 1               = 1 
            AND   zb.tid          = zlb.tid         
              AND ZB.EKSG_XD_ID = ?
              AND ZB.HIER_LFD = ?
              AND ZB.BESTELL_TYP  = 'DSD' 
              AND trunc(ZB.BESTELL_DAT) = trunc(?) 
              and  zb.eksg_xd_id              = ze.eksg_xd_id
              AND  ZB.PROJEKT_XD_ID  is NOT NULL) a,ma_nww_hier_ww_dat ac
             where 1=1
               and  TRUNC (SYSDATE) BETWEEN ac.gueltig_ab AND ac.gueltig_bis   
                and ac.art_nr=a.art_nr
               )x
               where 1=1
               and x.rn=1
  """

  val additionalinfo = """
                                  SELECT xd.art_nr as ART_NR
                                  ,xd.var as VAR
                                  ,xd.gebi_nr as GEBI
                                  ,sched.lieferzeit1 as Leadtime
                                  ,(sched.kz_bestelltag_mo||sched.kz_bestelltag_di||sched.kz_bestelltag_mi||sched.kz_bestelltag_do||sched.kz_bestelltag_fr||sched.kz_bestelltag_sa||sched.kz_bestelltag_so) as orderdays
                                  FROM zb_best_schema_artikel_xd xd,
                                  zb_best_schema_hier_lief_wo_xd sched
                                  WHERE 1=1
                                  and xd.art_nr=?
                                  AND xd.var     =?
                                  AND xd.gebi_nr =?
                                  AND TRUNC(sysdate) BETWEEN xd.gueltig_ab AND xd.gueltig_bis
                                  AND xd.best_schema_xd_id=sched.best_schema_xd_id
    
              """

  val setSgArticleInfoQry = """select trans_dat as tdate,art_nr as artnr, var as var , gebi_nr as gebinr,hier_lfd as stid, tot_sales as tsales,promo_sales as psales, std_sales as stsales, last_recpt as lastrcp,
                          last_recpt_corr as lastrcpcor, last_stk_corr as laststkcor,last_recpt_dat as lastrcpdat, last_recpt_corr_dat as lastrcpcordat, last_stk_dat as laststkdat , menge_stk from zb_t_markt_sales
                          where art_nr=? and var=? and hier_lfd=?
                          and trans_dat >trunc(sysdate-8)
                          order by trans_dat"""

  val osSheduleArtQry = """
   select distinct os.gueltig_ab validfrom,os.gueltig_bis validuntil,0 stNr,art.art_nr artNr,art.var varNr,art.gebi_nr gebiNr, osSch.best_schema_hier_lief_wo_xd_id schedId, os.best_schema_xd_id osId, osSch.hier_lfd stHLfd, osSch.lieferzeit1 osDLt1, osSch.lieferzeit2 osDLt2,
	 osSch.kz_bestelltag_mo od1Mo, osSch.kz_bestelltag_di od1Di, osSch.kz_bestelltag_mi od1Mi, osSch.kz_bestelltag_do od1Do, osSch.kz_bestelltag_fr od1Fr, osSch.kz_bestelltag_sa od1Sa, osSch.kz_bestelltag_so od1So,
	 osSch.kz_zweite_lief_mo od2Mo, osSch.kz_zweite_lief_di od2Di, osSch.kz_zweite_lief_mi od2Mi, osSch.kz_zweite_lief_do od2Do, osSch.kz_zweite_lief_fr od2Fr, osSch.kz_zweite_lief_sa od2Sa, osSch.kz_zweite_lief_so od2So,
     osSch.lieferzeit1_mo lt1Mo, osSch.lieferzeit1_di lt1Di, osSch.lieferzeit1_mi lt1Mi, osSch.lieferzeit1_do lt1Do, osSch.lieferzeit1_fr lt1Fr, osSch.lieferzeit1_sa lt1Sa, osSch.lieferzeit1_so lt1So,
     osSch.lieferzeit2_mo lt2Mo, osSch.lieferzeit2_di lt2Di, osSch.lieferzeit2_mi lt2Mi, osSch.lieferzeit2_do lt2Do, osSch.lieferzeit2_fr lt2Fr, osSch.lieferzeit2_sa lt2Sa, osSch.lieferzeit2_so lt2So
	from  zb_best_schema_xd os, zb_best_schema_hier_lief_wo_xd osSch, zb_best_schema_artikel_xd art,zb_temp_artvargebi tempart
	where osSch.best_schema_xd_id = os.best_schema_xd_id
  and sysdate between os.gueltig_ab and os.gueltig_bis   
    and osSch.export_kz <> 2
    and osSch.hier_lfd in (?,?)
    and art.art_nr = tempart.art_nr
    and art.var =tempart.var
    and art.gebi_nr =tempart.gebi_nr
    and sysdate between art.gueltig_ab and art.gueltig_bis   """

  val getStoreSalesInfoQry = """
      select distinct trans_dat as tdate,sales.art_nr as artnr, sales.var as var , sales.gebi_nr as gebinr,sales.SG_NR sgNr,sales.hier_lfd as stid, tot_sales as tsales,promo_sales as psales, std_sales as stsales,CASE WHEN sales.depot_transfer < 0 THEN (sales.depot_transfer*(-1)) ELSE sales.depot_transfer END DTSALES, last_recpt as lastrcp,
                          last_recpt_corr as lastrcpcor, last_stk_corr as laststkcor,last_recpt_dat as lastrcpdat, last_recpt_corr_dat as lastrcpcordat, last_stk_dat as laststkdat
                          ,next_ORD_DAT nextorderday ,over_NEXT_ORD_DAT overnextorderday ,Next_DEL_DAT_1 nextdelday1,Next_DEL_DAT_2 nextdelday2,over_NEXT_DEL_DAT_1 overnextdelday1,over_NEXT_DEL_DAT_2 overnextdelday2
                          ,sales.ORDER_DAYS_FLAG orddays,sales.DEL_DAYS_FLAG deldays,sales.LEAD_TIME leadtime, sales.lief_nr supplier,menge_stk,sales.PROMO_ID as promoid, sales.PROMO_BUDGET as promobudget, sales.GMS_ST_NO as stNo, sales.SELLOUT_STOCK as sellstock, sales.SELLOUT_STOCK_SALES as sellstocksales, sales.SELLOUT_DMS as selldms
                           from zb_t_markt_sales sales  
                where 1=1     
                and sales.eksg_xd_id = ?      
                and sales.hier_lfd = ?
                and sales.trans_dat between trunc(?-15) and trunc(?)
                
   """
  val getOpenOrdersQry = """
    select b.tid_lief,a.liefer_dat delDay, b.markt_bestell_nr_1 ordNr1, b.markt_bestell_nr_2 ordNr2, b.markt_bestell_nr_3 ordNr3, b.markt_bestell_nr_4 ordNr4,
       b.art_nr artNr, b.var varNr, b.gebi_nr gebiNr, 0 sgNr, a.bestell_typ ordtype, b.STATUS_EXPORT_STORE status,
       b.soll_menge_1 wish1, b.soll_menge_2 wish2, b.soll_menge_3 wish3, b.soll_menge_4 wish4,
       b.akt_menge_1 ordqty1, b.akt_menge_2 ordqty2, b.akt_menge_3 ordqty3, b.akt_menge_4 ordqty4
  from zb_bestellung a, zb_bkz_verteilung b --,zb_t_temp_markt_sg_info c
 where 1 = 1
   and a.tid = b.tid
   and a.bestell_typ in ('STAS', 'PRED', 'BBST', 'RUST', 'SSSO' )
   and a.liefer_dat >= trunc(sysdate)
   and (((nvl(b.soll_menge_1,0) > 0 or nvl(b.soll_menge_2,0) > 0 or nvl(b.soll_menge_3,0) > 0 or nvl(b.soll_menge_4,0) > 0) and a.bestell_dat = trunc(sysdate))
        or ((nvl(b.akt_menge_1,0) > 0 or nvl(b.akt_menge_2,0) > 0 or nvl(b.akt_menge_3,0) > 0 or nvl(b.akt_menge_4,0) > 0 )
        and b.STATUS_EXPORT_STORE in ('EXP','EPR')))
   and a.hier_lfd = ?
   and a.eksg_xd_id = ?
-- group by a.liefer_dat, b.markt_bestell_nr_1, b.markt_bestell_nr_2, b.markt_bestell_nr_3, b.markt_bestell_nr_4,
--          b.art_nr, b.var, b.gebi_nr, a.bestell_typ, b.STATUS_EXPORT_STORE, b.soll_menge_1, b.soll_menge_2, b.soll_menge_3, b.soll_menge_4
 union
SELECT 0 tid_lief,o.liefer_dat delDay, o.bestell_nr ordNr1, null ordNr2, null ordNr3, null ordNr4,
       oa.art_nr artNr, oa.var varNr, oa.gebi_nr gebiNr, 0 sgNr, o.bestell_typ ordType, bestell_status status,
       0 wish1, 0 wish2, 0 wish3, 0 wish4, oa.soll_menge ordqty1, 0 ordqty2, 0 ordqty3, 0 ordqty4
  FROM zb_bestellung o, zb_lief_bestellung oa --,zb_t_temp_markt_sg_info c
 WHERE o.tid = oa.tid
   AND o.bestell_typ = 'DSD'
   AND (o.bestell_dat = TRUNC(sysdate) OR (o.bestell_status = 'EXP' AND NVL(oa.soll_menge,0) > 0))
   AND o.liefer_dat >= TRUNC(sysdate)
   and o.hier_lfd = ?
   and o.eksg_xd_id = ?
 union
SELECT 0 tid_lief,b.liefer_dat delDay, 0 ordNr1, 0 ordNr2, 0 ordNr3, 0 ordNr4,
       zpa.art_nr artNr, zpa.var varNr, zpa.gebi_nr gebiNr, 0 sgNr, 'IMP' ordType, 'WAIT' status,
       0 wish1, 0 wish2, 0 wish3, 0 wish4, 0 ordqty1, 0 ordqty2, 0 ordqty3, 0 ordqty4
  FROM zb_t_markt_best_temp_xd a, zb_t_markt_best_temp_art_xd b, zb_projektartikel_xd zpa
 where a.markt_best_temp_xd_id = b.markt_best_temp_xd_id
   and b.projektartikel_xd_id = zpa.projektartikel_xd_id
   and a.bestell_dat = trunc(sysdate)
   and a.status = 'WAIT'
   and a.best_ende_zeit = 2
   and a.hier_lfd = ?
   and a.eksg = ?
  
   """
  
  
   val  getOpenOrdersQryForMovie ="""
    select b.tid_lief,a.bestell_dat orderDay, a.liefer_dat delDay, b.markt_bestell_nr_1 ordNr1, b.markt_bestell_nr_2 ordNr2, b.markt_bestell_nr_3 ordNr3, b.markt_bestell_nr_4 ordNr4,
       b.art_nr artNr, b.var varNr, b.gebi_nr gebiNr, 0 sgNr, a.bestell_typ ordtype, b.STATUS_EXPORT_STORE status,
       b.soll_menge_1 wish1, b.soll_menge_2 wish2, b.soll_menge_3 wish3, b.soll_menge_4 wish4,
       b.akt_menge_1 ordqty1, b.akt_menge_2 ordqty2, b.akt_menge_3 ordqty3, b.akt_menge_4 ordqty4
  from zb_bestellung a, zb_bkz_verteilung b --,zb_t_temp_markt_sg_info c
 where 1 = 1
   and a.tid = b.tid
   and a.bestell_typ in ('STAS','PRED','BBST','RUST','SSSO')
   and a.liefer_dat >= trunc(sysdate)
   and (((nvl(b.soll_menge_1,0) > 0 or nvl(b.soll_menge_2,0) > 0 or nvl(b.soll_menge_3,0) > 0 or nvl(b.soll_menge_4,0) > 0 ) and a.bestell_dat = trunc(sysdate))
       or ((nvl(b.akt_menge_1,0) > 0 or nvl(b.akt_menge_2,0) > 0 or nvl(b.akt_menge_3,0) > 0 or nvl(b.akt_menge_4,0) > 0) and b.STATUS_EXPORT_STORE in ('EXP','EPR'))) 
   and a.hier_lfd = ?
   and a.eksg_xd_id = ?
 --group by a.bestell_dat, a.liefer_dat, b.markt_bestell_nr_1, b.markt_bestell_nr_2, b.markt_bestell_nr_3, b.markt_bestell_nr_4, b.art_nr, b.var, b.gebi_nr,
  --     a.bestell_typ, b.STATUS_EXPORT_STORE, b.soll_menge_1, b.soll_menge_2, b.soll_menge_3, b.soll_menge_4
 union all
SELECT 0 tid_lief,o.bestell_dat orderDay, o.liefer_dat delDay, o.bestell_nr ordNr1, null ordNr2, null ordNr3, null ordNr4,
       oa.art_nr artNr, oa.var varNr, oa.gebi_nr gebiNr, 0 sgNr, o.bestell_typ ordType,  bestell_status status,
       0 wish1, 0 wish2, 0 wish3, 0 wish4, oa.soll_menge ordqty1, 0 ordqty2, 0 ordqty3, 0 ordqty4
  FROM zb_bestellung o, zb_lief_bestellung oa --,zb_t_temp_markt_sg_info c
 WHERE o.tid = oa.tid
   AND o.bestell_typ = 'DSD'
   AND (o.bestell_dat = TRUNC(sysdate) OR (o.bestell_status = 'EXP' AND NVL(oa.soll_menge,0) > 0 ))
   AND o.liefer_dat >= TRUNC(sysdate)
   and o.hier_lfd = ?
   and o.eksg_xd_id = ?
 union all
SELECT 0 tid_lief,a.bestell_dat orderDay, b.liefer_dat delDay, 0 ordNr1, 0 ordNr2, 0 ordNr3, 0 ordNr4,
       zpa.art_nr artNr, zpa.var varNr, zpa.gebi_nr gebiNr, 0 sgNr, 'IMP' ordType, 'WAIT' status,
       0 wish1, 0 wish2, 0 wish3, 0 wish4, b.soll_menge ordqty1, b.soll_menge_2 ordqty2, b.soll_menge_3 ordqty3, b.soll_menge_4 ordqty4
  FROM zb_t_markt_best_temp_xd a, zb_t_markt_best_temp_art_xd b, zb_projektartikel_xd zpa
 where a.markt_best_temp_xd_id = b.markt_best_temp_xd_id
   and b.projektartikel_xd_id = zpa.projektartikel_xd_id
   and a.bestell_dat = trunc(sysdate)
   and a.status = 'WAIT'
   and a.best_ende_zeit = 2
   and a.hier_lfd = ?
   and a.eksg = ?
    """

  val suppNameQry = """ 		
							select  li.match_name as suppName 
							from li_allg liallg , li_lieferant li 
							where 1=1 
							and trunc(?) between trunc(liallg.gueltig_ab) and trunc(liallg.gueltig_bis)
							and li.lief_nr = liallg.lief_nr 
							and li.lief_nr = ?  
  			
    """
  
  val storeTourSelection = """select tour1,tour2,tour3,tour4 from zb_store_tour where EKSG =? and HIER_LFD =? and trunc(?) between GUELTIG_AB
    and GUELTIG_BIS"""

  val orderQuery = """
    SELECT ZBL.ART_NR as art_nr, ZBL.VAR as var,zbl.GEBI_NR as gebi_nr, zb.ERSTE_ZWEITE_LIEF_KZ as cot ,ZB.BESTELL_NR AS ORDNO,ZBL.soll_menge as ordQty,zb.bestell_status as ordstatus
      FROM ZB_BESTELLUNG ZB ,ZB_LIEF_BESTELLUNG ZBL , ZB_TEMP_UFM_ART_DC ZBT
     WHERE ZB.TID=ZBL.TID
     AND ZBT.ART_NR=ZBL.ART_NR
     AND ZBT.VAR=ZBL.VAR
     AND ZBT.GEBI_NR=ZBL.GEBI_NR
    AND  ZBT.BESTELL_TYP =  'DSD' -- order type DSD PI_BESTELL_TYP 
    AND  ZB.BESTELL_TYP = ZBT.BESTELL_TYP
       AND TRUNC(ZB.BESTELL_DAT) = TRUNC(?)  -- order dat( mostly sysdate) PI_BESTELL_DAT
      -- AND ZB.LIEFER_DAT  = ZBT.LIEFER_DAT -- supplier dat PI_LIEFER_DAT
      AND ZB.LIEF_NR=  ZBT.LIEF_NR  -- supplier L_LIEF_NR
    AND ZB.ERSTE_ZWEITE_LIEF_KZ =zbt.ERSTE_ZWEITE_LIEF_KZ  -- cot PI_ERSTE_ZWEITE_LIEF_KZ
      AND ZB.HIER_LFD =?    
     AND ZBT.KZ_SORTIMENT_TYP = 4
      """

  def cotTimeQry(proIds: String ,Storehierlfd:String) = {
    """
  select distinct 
 pro.projekt_xd_id proId,   
 NVL(PRO.COT1,EKSG.BEST_ENDE_ZEIT1) AS COT1, 
 NVL(PRO.COT2,EKSG.BEST_ENDE_ZEIT2) AS COT2,
nvl(eksg.HIER_LFD_MARKT,0) as sid
From  
   zb_eksg_best_ende_xd eksg 
   ,zb_projekte_xd  pro 
   ,zb_t_liefertage lief 
   ,ZB_EKSG_XD  EK 
  ,ZB_BESTELLUNG B 
where lief.projekt_xd_id=pro.projekt_xd_id 
  AND PRO.PROJEKT_XD_ID  = B.PROJEKT_XD_ID 
  and eksg.eksg_xd_id=pro.eksg_xd_id 
  AND EK.EKSG_XD_ID=PRO.EKSG_XD_ID 
 and  pro.projekt_xd_id in( """ + proIds + """  ) 
 and nvl(eksg.HIER_LFD_MARKT,0) in (""" + Storehierlfd + """, 0)
  AND TRUNC(?) = TRUNC(BESTELL_DAT) ORDER BY 1
  """
 

  }
  
  private val assortmentLevelCutoffTimes = """  
   SELECT DISTINCT pro.projekt_xd_id,
  EK.EKSG,
  max(NVL(PRO.COT1,EKSG.BEST_ENDE_ZEIT1)) AS COT1,
max (
  CASE
    WHEN lief.liefertag_2 IS NOT NULL
    THEN NVL(PRO.COT2,EKSG.BEST_ENDE_ZEIT2)
    ELSE NULL
  END ) AS COT2,
  NVL(eksg.HIER_LFD_MARKT,0) AS sid
FROM zb_eksg_best_ende_xd eksg ,
  zb_projekte_xd pro ,
  zb_t_liefertage lief ,
  ZB_EKSG_XD EK ,
  ZB_BESTELLUNG B
WHERE lief.projekt_xd_id=pro.projekt_xd_id
  and lief.order_date=trunc(sysdate)
AND PRO.PROJEKT_XD_ID = B.PROJEKT_XD_ID
AND EKSG.EKSG_XD_ID=EK.EKSG_XD_ID
AND TRUNC(SYSDATE) BETWEEN PRO.ZEITR_VON AND PRO.ZEITR_BIS
AND eksg.eksg_xd_id   =pro.eksg_xd_id
AND EK.EKSG_XD_ID     =PRO.EKSG_XD_ID
AND TRUNC(SYSDATE)    = TRUNC(BESTELL_DAT)
group by pro.projekt_xd_id,ek.eksg,eksg.HIER_LFD_MARKT
ORDER BY 1
"""

  val vkPriceQry = """
       select zb300K01.GET_KOLLI_VK_PREIS4UFM(art_nr,var,gebi_nr,hier_lfd,trunc(?) )vkprice_today,
          zb300K01.GET_KOLLI_VK_PREIS4UFM(art_nr,var,gebi_nr,hier_lfd,trunc(gueltig_ab) )vkprice_delday1,
          case when gueltig_bis is not null then zb300K01.GET_KOLLI_VK_PREIS4UFM(art_nr,var,gebi_nr,hier_lfd,trunc(gueltig_bis) ) else null end  vkprice_delday2 
          , art_nr,var,gebi_nr
          from  ZB_TEMP_ARTVARGEBI_SUPP 
       """
  
  
 val noNightRunStocQuery ="""With UNPLANNED_ART as
( select /*+ materialize */ hier_lfd, art_nr, var, gebi_nr
from zb_t_markt_sales
where trunc(trans_dat) = trunc(?) -1
and eksg_xd_id =?
and hier_lfd = ?
and nvl(menge_stk, 0) > 0 
minus
(select a.hier_lfd, b.art_nr, b.var, b.gebi_nr
from zb_bestellung a, zb_bkz_verteilung b
where  a.tid = b.tid
and trunc(bestell_dat) = trunc(?)
and hier_lfd = ?
and a.eksg_xd_id = ?
and a.bestell_typ in ('STAS', 'BBST')

 
union all
select c.hier_lfd, d.art_nr, d.var, d.gebi_nr
from zb_bestellung c, zb_lief_bestellung d
where 1=1
and trunc(c.bestell_dat) = trunc(?)
and c.eksg_xd_id = ?
and c.bestell_typ = 'DSD'
and hier_lfd = ?
and c.tid = d.tid
and trunc(c.erst_dat) < trunc(c.bestell_dat)) )
select distinct sc.sg_nr,
decode(p.kz_sortiment_typ,0,'BBXD',1,'BBXD',3,'BBXD',2,'STAS',4,'DSD') ordTyp,
t.lager_lief_nr lagernr,pa.art_nr art_nr,pa.var var,pa.gebi_nr gebi_nr,sc.hier_lfd,p.eksg_xd_id,pa.PROJEKTARTIKEL_XD_ID as projectArtId,
p.PROJEKT_XD_ID as projId ,sc.VK_GEBI_NR as SKU
from zb_projekte_xd p,
zb_projektartikel_xd pa,
zb_bestellung t,
ZB_T_TEMP_MARKT_SG_INFO sc ,
UNPLANNED_ART d
where 1=1
AND t.bestell_typ in ('BBST','STAS','DSD')
and p.projekt_xd_id=pa.projekt_xd_id
and p.projekt_xd_id=t.projekt_xd_id
and d.art_nr=sc.art_nr
and d.var=sc.var
and d.gebi_nr=sc.gebi_nr
and d.hier_lfd=sc.hier_lfd
AND t.hier_lfd=d.hier_lfd
AND PA.art_nr=sc.art_nr
and PA.var=sc.var
and PA.gebi_nr=sc.gebi_nr
and trunc(?) between p.zeitr_von and p.zeitr_bis
and trunc(?) between pa.gueltig_ab and pa.gueltig_bis
"""
  
  

val noNightRunQry2Part2 = 
  """SELECT distinct sales.sg_nr,o.bestell_typ,o.lager_lief_nr, oa.art_nr art_nr, oa.var var,oa.gebi_nr gebi_nr
,o.hier_lfd,o.LAGER_LIEF_NR,oa.PROJEKTARTIKEL_XD_ID ,o.PROJEKT_XD_ID ,oa.VK_SKU_GEBI_NR
FROM zb_bestellung o, zb_lief_bestellung oa, zb_t_markt_sales sales
WHERE o.tid = oa.tid
and trunc(sales.trans_dat)=trunc(sysdate-1)
and sales.art_nr=oa.art_nr
and sales.var=oa.var
and sales.gebi_nr=oa.gebi_nr
and sales.eksg_xd_id=o.eksg_xd_id
AND o.bestell_typ = 'DSD'
AND o.bestell_status = 'EXP'
and trunc(o.bestell_dat)>=trunc(sysdate)-15
and sales.menge_stk>0
and o.hier_lfd = ?
and o.eksg_xd_id = ?



and not exists ( select 1 FROM zb_bestellung ord, zb_lief_bestellung oart
WHERE ord.tid = oart.tid
AND ord.bestell_typ = 'DSD'
AND ord.bestell_dat = TRUNC(?)
AND oart.art_nr=oa.art_nr
and oart.var=oa.var
and oart.gebi_nr=oa.gebi_nr
and ord.hier_lfd=o.hier_lfd
and ord.eksg_xd_id=o.eksg_xd_id
and ord.hier_lfd=?
and ord.eksg_xd_id =?
 )
    
    """
    
  val noNightRunQry="""
      select distinct sales.sg_nr sgnr,DECODE (a.bestell_typ,'BBST', 'BBXD','RUST','BBXD','STAS','STAS','PRED','STAS','SSSO','STAS') ordTyp,a.lager_lief_nr lagernr,b.art_nr art_nr,b.var var,b.gebi_nr gebi_nr,a.hier_lfd,a.eksg_xd_id,b.PROJEKTARTIKEL_XD_ID as projectArtId,a.PROJEKT_XD_ID as projId ,b.VK_SKU_GEBI_NR as SKU
from zb_bestellung a,
zb_bkz_verteilung b,
zb_t_markt_sales sales
where trunc(trans_dat)=trunc(sysdate-1)
and trunc(bestell_dat)>=trunc(sysdate-15)
and a.tid=b.tid
and a.hier_lfd=sales.hier_lfd
and sales.art_nr=b.art_nr
and sales.var=b.var
and sales.gebi_nr=b.gebi_nr
and sales.eksg_xd_id=a.eksg_xd_id 
   and nvl(menge_stk,0)>0
   and not exists ( SELECT 1
  FROM zb_bestellung s, zb_bkz_verteilung sa
 WHERE s.tid = sa.tid
   AND s.bestell_dat = trunc(?) 
   and s.bestell_typ in ('STAS','BBST')
     AND sales.art_nr=sa.art_nr
   and sales.var=sa.var
   and sales.gebi_nr=sa.gebi_nr
  -- and sales.hier_lfd=s.hier_lfd
   --and sales.eksg_xd_id=s.eksg_xd_id
   and s.hier_lfd=?
   and s.eksg_xd_id =?
   )
    and not exists ( SELECT  1
      FROM zb_bestellung o, zb_lief_bestellung oa
       WHERE o.tid = oa.tid
         AND o.bestell_typ = 'DSD'
         AND o.bestell_dat = TRUNC(?) 
         AND sales.art_nr=oa.art_nr
   and sales.var=oa.var
   and sales.gebi_nr=oa.gebi_nr
 --  and sales.hier_lfd=o.hier_lfd
 ---  and sales.eksg_xd_id=o.eksg_xd_id
   and o.hier_lfd=?
   and o.eksg_xd_id=?
   )
   and sales.eksg_xd_id=?
 and sales.HIER_LFD=?

    """
  
  val openOrdersforProc7ArticleForMovie1 ="""
    select a.bestell_dat orderDay, a.liefer_dat delDay,b.art_nr artNr, b.var varNr, b.gebi_nr gebiNr, 0 sgNr, a.bestell_typ ordtype      
  from zb_bestellung a, zb_bkz_verteilung b 
 where 1 = 1
   and a.tid = b.tid
   and a.bestell_typ in ('STAS','PRED','BBST','RUST','SSSO')
   and a.bestell_dat = trunc(sysdate)
   and a.liefer_dat >= trunc(sysdate)
   and b.STATUS_EXPORT_STORE in ('EXP','EPR')
   and a.hier_lfd = ?
   and a.eksg_xd_id = ?
   and b.art_nr =?
   and b.var =?
   and b.gebi_nr =?"""
  
  val openOrdersforProc7ArticleForMovie2 ="""
 union all
SELECT o.bestell_dat orderDay, o.liefer_dat delDay,oa.art_nr artNr, oa.var varNr, oa.gebi_nr gebiNr, 0 sgNr, o.bestell_typ ordType
  FROM zb_bestellung o, zb_lief_bestellung oa --,zb_t_temp_markt_sg_info c
 WHERE o.tid = oa.tid
   AND o.bestell_typ = 'DSD'
   AND (o.bestell_dat = TRUNC(sysdate))
   AND o.liefer_dat >= TRUNC(sysdate)
   and o.hier_lfd = ?
   and o.eksg_xd_id = ?
   and oa.art_nr =?
   and oa.var =?
   and oa.gebi_nr =?
 union all
SELECT a.bestell_dat orderDay, b.liefer_dat delDay, zpa.art_nr artNr, zpa.var varNr, zpa.gebi_nr gebiNr, 0 sgNr, 'IMP' ordType
  FROM zb_t_markt_best_temp_xd a, zb_t_markt_best_temp_art_xd b, zb_projektartikel_xd zpa
 where a.markt_best_temp_xd_id = b.markt_best_temp_xd_id
   and b.projektartikel_xd_id = zpa.projektartikel_xd_id
   and a.bestell_dat = trunc(sysdate)
   and a.status = 'WAIT'
   and a.best_ende_zeit = 2
   and a.hier_lfd = ?
   and a.eksg = ?
   and zpa.art_nr =?
   and zpa.var =?
   and zpa.gebi_nr =?
       """
  val storeStocBc2ArtQuery ="""
    WITH filtered_sales AS (
    SELECT 
        sg_nr, art_nr, var, gebi_nr, hier_lfd, eksg_xd_id, trans_dat, menge_stk
    FROM 
        zb_t_markt_sales
    WHERE trans_dat >= TRUNC(SYSDATE - 1)
      AND trans_dat < TRUNC(SYSDATE)
),
filtered_ma_data AS (
    SELECT 
        art_nr, var, ek_gebi_nr AS gebi_nr, hier_lfd, sperr_stat, gueltig_ab, gueltig_bis
    FROM 
        zb_ma_nww_aufl_dat
    WHERE 
        trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis
        AND sperr_stat = 2
),
filtered_bestellungen AS (
    SELECT 
        a.tid, a.bestell_typ, a.bestell_dat, a.hier_lfd, a.LAGER_LIEF_NR, a.PROJEKT_XD_ID, a.eksg_xd_id
    FROM 
        zb_bestellung a
    WHERE 
        a.bestell_dat >= (SYSDATE - 15) -- Using date range without TRUNC
        AND a.bestell_dat < SYSDATE
        AND a.bestell_typ IN ('STAS', 'PRED', 'BBST', 'RUST', 'SSSO')
),
filtered_lief_bestellungen AS (
    SELECT 
        o.tid, o.bestell_typ, o.bestell_status, o.hier_lfd, o.LAGER_LIEF_NR, o.PROJEKT_XD_ID, o.eksg_xd_id
    FROM 
        zb_bestellung o
    WHERE 
        o.bestell_dat >= (SYSDATE - 15) -- Using date range without TRUNC
        AND o.bestell_dat < SYSDATE
        AND o.bestell_status = 'EXP'
        AND o.bestell_typ = 'DSD'
)
-- Standard Orders (STAS, PRED, BBST, RUST, SSSO)
SELECT 
    b.art_nr AS artNr,
    b.var AS varNr,
    b.gebi_nr AS gebiNr,
    CASE a.bestell_typ
            WHEN 'BBST' THEN 'BBXD'
            WHEN 'RUST' THEN 'BBXD'
            ELSE 'STAS'
        END AS ordTyp,
    a.hier_lfd,
    a.LAGER_LIEF_NR AS dcNr,
    b.PROJEKTARTIKEL_XD_ID AS projectArtId,
    a.PROJEKT_XD_ID AS projId,
    b.VK_SKU_GEBI_NR AS SKU,
    c.SG_NR,
    d.sperr_stat AS bccode
FROM 
    filtered_bestellungen a
JOIN 
    zb_bkz_verteilung b ON a.tid = b.tid
JOIN 
    filtered_sales c ON b.art_nr = c.art_nr AND b.var = c.var AND b.gebi_nr = c.gebi_nr AND c.hier_lfd = a.hier_lfd AND c.eksg_xd_id = a.eksg_xd_id
JOIN 
    filtered_ma_data d ON b.art_nr = d.art_nr AND b.var = d.var AND b.gebi_nr = d.gebi_nr AND a.hier_lfd = d.hier_lfd
WHERE 
    c.menge_stk > 0
    AND b.STATUS_EXPORT_STORE IN ('EXP', 'EPR')
    AND a.hier_lfd = ? 
    AND a.eksg_xd_id = ?

UNION 

-- DSD Orders
SELECT 
    oa.art_nr AS artNr,
    oa.var AS varNr,
    oa.gebi_nr AS gebiNr,
    o.bestell_typ AS ordTyp,
    o.hier_lfd,
    o.LAGER_LIEF_NR AS dcNr,
    oa.PROJEKTARTIKEL_XD_ID AS projectArtId,
    o.PROJEKT_XD_ID AS projId,
    oa.VK_SKU_GEBI_NR AS SKU,
    c.SG_NR,
    d.sperr_stat AS bccode
FROM 
    filtered_lief_bestellungen o
JOIN 
    zb_lief_bestellung oa ON o.tid = oa.tid
JOIN 
    filtered_sales c ON oa.art_nr = c.art_nr AND oa.var = c.var AND oa.gebi_nr = c.gebi_nr AND c.hier_lfd = o.hier_lfd AND c.eksg_xd_id = o.eksg_xd_id
JOIN 
    filtered_ma_data d ON oa.art_nr = d.art_nr AND oa.var = d.var AND oa.gebi_nr = d.gebi_nr AND o.hier_lfd = d.hier_lfd
WHERE 
    NVL(oa.soll_menge, 0) > 0
    AND c.menge_stk > 0
    AND o.hier_lfd = ? 
    AND o.eksg_xd_id = ? """
  val openOrdersBC2ArtQuery = """
     WITH filtered_sales AS (
    SELECT 
        sg_nr,
        art_nr,
        var,
        gebi_nr,
        hier_lfd,
        eksg_xd_id,
        trans_dat
        
    FROM 
        zb_t_markt_sales
   WHERE trans_dat >= TRUNC(SYSDATE - 1)
      AND trans_dat < TRUNC(SYSDATE)
),
filtered_ma_data AS (
    SELECT 
        art_nr,
        var,
        ek_gebi_nr AS gebi_nr,
        hier_lfd,
        sperr_stat,
        gueltig_ab,
        gueltig_bis
    FROM 
        zb_ma_nww_aufl_dat
    WHERE 
        trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis
        AND sperr_stat = 2
)
-- Standard Orders (STAS, PRED, BBST, RUST, SSSO)
SELECT 
    b.art_nr AS artNr,
    b.var AS varNr,
    b.gebi_nr AS gebiNr,
  CASE a.bestell_typ
            WHEN 'BBST' THEN 'BBXD'
            WHEN 'RUST' THEN 'BBXD'
            ELSE 'STAS'
        END AS ordTyp,
    a.hier_lfd,
    a.LAGER_LIEF_NR AS dcNr,
    b.PROJEKTARTIKEL_XD_ID AS projectArtId,
    a.PROJEKT_XD_ID AS projId,
    b.VK_SKU_GEBI_NR AS SKU,
    c.SG_NR,
    ma.sperr_stat AS bccode
FROM 
    zb_bestellung a
JOIN 
    zb_bkz_verteilung b ON a.tid = b.tid
JOIN 
    filtered_sales c ON b.art_nr = c.art_nr AND b.var = c.var AND b.gebi_nr = c.gebi_nr AND c.hier_lfd = a.hier_lfd AND c.eksg_xd_id = a.eksg_xd_id
JOIN 
    filtered_ma_data ma ON b.art_nr = ma.art_nr AND b.var = ma.var AND b.gebi_nr = ma.gebi_nr AND a.hier_lfd = ma.hier_lfd
WHERE 
       a.bestell_dat >= (SYSDATE - 15)  -- Optimized date condition without trunc
    AND a.bestell_dat < SYSDATE 
    AND a.liefer_dat >= trunc(sysdate)
    AND a.bestell_typ IN ('STAS', 'PRED', 'BBST', 'RUST', 'SSSO')
    AND b.STATUS_EXPORT_STORE IN ('EXP', 'EPR')
  AND a.hier_lfd = ? 
    AND a.eksg_xd_id = ?

UNION

-- DSD Orders
SELECT 
    oa.art_nr AS artNr,
    oa.var AS varNr,
    oa.gebi_nr AS gebiNr,
    o.bestell_typ AS ordTyp,
    o.hier_lfd,
    o.LAGER_LIEF_NR AS dcNr,
    oa.PROJEKTARTIKEL_XD_ID AS projectArtId,
    o.PROJEKT_XD_ID AS projId,
    oa.VK_SKU_GEBI_NR AS SKU,
    c.SG_NR,
    ma.sperr_stat AS bccode
FROM 
    zb_bestellung o
JOIN 
    zb_lief_bestellung oa ON o.tid = oa.tid
JOIN 
    filtered_sales c ON oa.art_nr = c.art_nr AND oa.var = c.var AND oa.gebi_nr = c.gebi_nr AND c.hier_lfd = o.hier_lfd AND c.eksg_xd_id = o.eksg_xd_id
JOIN 
    filtered_ma_data ma ON oa.art_nr = ma.art_nr AND oa.var = ma.var AND oa.gebi_nr = ma.gebi_nr AND o.hier_lfd = ma.hier_lfd
WHERE 
      o.bestell_dat >= (SYSDATE - 15)  -- Optimized date condition without trunc
    AND o.bestell_dat < SYSDATE 
    AND o.liefer_dat >= trunc(sysdate)
    AND o.bestell_status = 'EXP'
    AND o.bestell_typ = 'DSD'
  AND o.hier_lfd = ?
    AND o.eksg_xd_id = ? """
  
  val openOrdersStocArticlesQuery1 = """ select b.art_nr artNr,b.var varNr,b.gebi_nr gebiNr,  DECODE (a.bestell_typ,'BBST', 'BBXD','RUST','BBXD','STAS','STAS','PRED','STAS','STAS' ) ordTyp  
     ,a.hier_lfd ,a.LAGER_LIEF_NR as dcNr,b.PROJEKTARTIKEL_XD_ID as projectArtId,a.PROJEKT_XD_ID as projId,b.VK_SKU_GEBI_NR as SKU, c.SG_NR SG_NR
  from zb_bestellung a, zb_bkz_verteilung b ,zb_t_markt_sales c 
where 1 = 1
   and a.tid = b.tid
   and trunc(c.trans_dat)=trunc(sysdate)-1
   and a.hier_lfd=c.hier_lfd
   and b.art_nr=c.art_nr
   and b.var=c.var
   and b.gebi_nr=c.gebi_nr """
  val openOrdersStocArticlesQuery2="""            
          and a.bestell_typ in ('STAS', 'PRED', 'BBST', 'RUST', 'SSSO' ) 
   and b.STATUS_EXPORT_STORE in ('EXP','EPR')
    and a.hier_lfd =?
   and a.eksg_xd_id = ?
 union
SELECT  oa.art_nr artNr, oa.var  varNr,oa.gebi_nr gebiNr,o.bestell_typ ordType
      ,o.hier_lfd,o.LAGER_LIEF_NR,oa.PROJEKTARTIKEL_XD_ID ,o.PROJEKT_XD_ID,oa.VK_SKU_GEBI_NR as SKU, c.SG_NR
  FROM zb_bestellung o, zb_lief_bestellung oa ,zb_t_markt_sales c
WHERE o.tid = oa.tid
  and trunc(c.trans_dat)=trunc(sysdate)-1
   AND o.bestell_typ = 'DSD'
    and o.hier_lfd=c.hier_lfd
   and oa.art_nr=c.art_nr
   and oa.var=c.var
   and oa.gebi_nr=c.gebi_nr   
   AND o.bestell_status = 'EXP'
   AND NVL(oa.soll_menge,0) > 0
   and o.hier_lfd = ?
  and o.eksg_xd_id = ? """
  
  //Modified openOrdersNoNightunQry for UFM-1200
  val openOrdersNoNightunQry1="""
        
WITH filtered_sales AS (
    SELECT *
    FROM zb_t_markt_sales
    WHERE trans_dat >= TRUNC(SYSDATE - 1)
      AND trans_dat < TRUNC(SYSDATE)
),
-- normal orders
std_orders AS (
    SELECT
        sales.sg_nr AS sgNr,
        CASE a.bestell_typ
            WHEN 'BBST' THEN 'BBXD'
            WHEN 'RUST' THEN 'BBXD'
            ELSE 'STAS'
        END AS ordTyp,
        a.lager_lief_nr AS dcNr,
        b.art_nr AS artNr,
        b.var AS varNr,
        b.gebi_nr AS gebiNr,
        a.hier_lfd,
        b.PROJEKTARTIKEL_XD_ID AS projectArtId,
        a.PROJEKT_XD_ID AS projId,
        b.VK_SKU_GEBI_NR AS sku
    FROM zb_bestellung a
    JOIN zb_bkz_verteilung b ON a.tid = b.tid
    JOIN filtered_sales sales
      ON sales.eksg_xd_id = a.eksg_xd_id
     AND sales.art_nr = b.art_nr
     AND sales.var = b.var
     AND sales.gebi_nr = b.gebi_nr
     AND sales.hier_lfd = a.hier_lfd
    WHERE a.bestell_typ IN ('STAS', 'PRED', 'BBST', 'RUST', 'SSSO')
      AND a.liefer_dat >= TRUNC(SYSDATE)
      AND a.bestell_dat >= TRUNC(SYSDATE) - 15
      AND b.STATUS_EXPORT_STORE IN ('EXP', 'EPR')
      AND a.hier_lfd = ?
      AND a.eksg_xd_id = ?
      
  """    
  val openOrdersNoNightunQry2 ="""
    AND NOT EXISTS (
          SELECT 1
          FROM zb_bestellung s
          JOIN zb_bkz_verteilung sa ON s.tid = sa.tid
          WHERE s.bestell_typ IN ('STAS', 'BBST', 'SSSO')
            AND s.bestell_dat >= TRUNC(SYSDATE)
            AND s.bestell_dat < TRUNC(SYSDATE + 1)
            AND sa.art_nr = b.art_nr
            AND sa.var = b.var
            AND sa.gebi_nr = b.gebi_nr
            AND s.hier_lfd = a.hier_lfd
            AND s.eksg_xd_id = a.eksg_xd_id
      )
)
  """
  val openOrdersNoNightunQry3="""
  ,

-- DSD Orders ===
dsd_orders AS (
    SELECT
        sales.sg_nr AS sgNr,
        o.bestell_typ AS ordTyp,
        o.lager_lief_nr AS dcNr,
        oa.art_nr AS artNr,
        oa.var AS varNr,
        oa.gebi_nr AS gebiNr,
        o.hier_lfd,
        oa.PROJEKTARTIKEL_XD_ID AS projectArtId,
        o.PROJEKT_XD_ID AS projId,
        oa.VK_SKU_GEBI_NR AS sku
    FROM zb_bestellung o
    JOIN zb_lief_bestellung oa ON o.tid = oa.tid
    JOIN filtered_sales sales
      ON sales.eksg_xd_id = o.eksg_xd_id
     AND sales.art_nr = oa.art_nr
     AND sales.var = oa.var
     AND sales.gebi_nr = oa.gebi_nr
     AND sales.hier_lfd = o.hier_lfd
    WHERE o.bestell_typ = 'DSD'
      AND o.bestell_status = 'EXP'
      AND o.bestell_dat >= TRUNC(SYSDATE) - 15
      AND o.liefer_dat >= TRUNC(SYSDATE)
      AND o.hier_lfd = ?
      AND o.eksg_xd_id = ?
      
    """
  val openOrdersNoNightunQry4 ="""
     AND NOT EXISTS (
          SELECT 1
          FROM zb_bestellung ord
          JOIN zb_lief_bestellung oart ON ord.tid = oart.tid
          WHERE ord.bestell_typ = 'DSD'
            AND ord.bestell_dat >= TRUNC(SYSDATE)
            AND ord.bestell_dat < TRUNC(SYSDATE + 1)
            AND oart.art_nr = oa.art_nr
            AND oart.var = oa.var
            AND oart.gebi_nr = oa.gebi_nr
            AND ord.hier_lfd = o.hier_lfd
            AND ord.eksg_xd_id = o.eksg_xd_id
      )
)
-- === Final Union of Both orders ===
(SELECT * FROM std_orders
UNION 
SELECT * FROM dsd_orders """
 
val aclCode4NoNR="""
    select art_klasse_dispo as asst_code ,temp.art_nr as art, temp.gebi_nr as gebi , temp.var as var from ma_nww_hier_art_kl_dat acl ,ZB_TEMP_ARTVARGEBI_SUPP temp
            WHERE 1=1
              AND acl.art_nr = temp.art_nr
              and acl.var = temp.var
              and acl.gebi_nr = temp.gebi_nr
              and acl.lief_nr = temp.lief_nr
              AND TRUNC(?) BETWEEN acl.gueltig_ab AND acl.gueltig_bis
              
           """

 
 val asstCode4NoNR = """ select ur6_srt as asst_code ,temp.art_nr as art, temp.gebi_nr as gebi , temp.var as var
                   from ma_nww_hier_ww_dat ass_code ,ZB_TEMP_ARTVARGEBI_supp temp
                    where 1=1
                   AND ass_code.art_nr = temp.art_nr
                    AND TRUNC(?) BETWEEN ass_code.gueltig_ab AND ass_code.gueltig_bis 
                  """
 
val skuQuery4openorders="""
     SELECT c.bas_gebi_nr as SKU ,zt.ART_NR ,zt.VAR,zt.GEBI_NR as vk_gebi 
    FROM
        ma_nww_zusfue_dat c,ZB_TEMP_ARTVARGEBI_supp zt
    WHERE
        1 = 1
        AND   trunc(?) BETWEEN c.gueltig_ab AND c.gueltig_bis
        AND   menge_bas_art IS NOT NULL
        AND   c.art_nr = zt.ART_NR
        AND   c.var = zt.VAR
        AND   c.gebi_nr = zt.GEBI_NR
        AND   ROWNUM < 2
  """
  def skuQuery(artnrs:String,vars:String,gebiNrs:String):String={
  
 val query="select distinct VK_GEBI_NR as SKU, art_nr,var,gebi_nr from ZB_T_TEMP_MARKT_SG_INFO where ART_NR in ("+artnrs+") and var in ("+vars+") and gebi_nr in ("+gebiNrs+") and HIER_LFD=? and EKSG_XD_ID=?"
  query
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
            ,art.groessen_text sizetext,art.MERCHANDISEGROUP as mercGrp
            ,ZB150K01.getSubsysNr(art.art_nr, art.var, art.gebi_nr, sysdate,?)  subsys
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
  
   def getsgStockTotQuery(sgNrs: String) = """ SELECT
    s.sg_nr AS sg,
    SUM(s.menge_stk) AS stock FROM
    zb_t_markt_sales s
    JOIN
    zb_eksg_xd eksg
    ON s.eksg_xd_id = eksg.eksg_xd_id
    WHERE
    s.trans_dat >= trunc(?) -1  AND s.trans_dat < TRUNC(sysdate)
    AND eksg.eksg = ?
    AND s.hier_lfd = ?
    AND s.sg_nr IS NOT NULL
    AND s.sg_nr IN (""" + sgNrs + """ )
    GROUP BY
    s.sg_nr
             """
                                              
  val qryforHierlfd = """ select bkz from zb_rt_bkz2_view  where  hier_lfd= ? and trunc(sysdate) between gueltig_ab and gueltig_bis """                                      

  val updateMarkdownQuery = """ update zb_t_markt_sales set sellout_stock= ? where trunc(trans_dat)=trunc(sysdate)-1 and art_nr=? and var=? and gebi_nr=? and hier_lfd= ? """

  val updateMarkdownSalesQuery =  """ update zb_t_markt_sales set sellout_stock_sales= ? where trunc(trans_dat)=trunc(sysdate)-1 and art_nr=? and var=? and gebi_nr=? and hier_lfd= ? """
}// end of StoreQtyGlue 