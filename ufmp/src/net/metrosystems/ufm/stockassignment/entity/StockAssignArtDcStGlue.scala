package net.metrosystems.ufm.stockassignment.entity

import java.sql.CallableStatement

import java.sql.Connection
import java.sql.ResultSet
import java.sql.SQLException
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil._
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.util.Date
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import net.metrosystems.base.web.RootAppConstants
import java.sql.PreparedStatement
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger
import StockAssignArtDcStGlue.log 
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.util.UFMUtils

object StockAssignArtDcStGlue {
	val log = UFMLogger.namedLog(classOf[StockAssignArtDcStGlue].getCanonicalName())	
}

@serializable
case class StockAssignArtDcStGlue() extends DBGlue[StockAssignArtDcStEntity] {

  def defaultMapping = (rs: ResultSet) => new StockAssignArtDcStEntity(
  		rs.getDate("bestell_dat"),
        rs.getDate("liefer_dat"),
        rs.getShort("sortierung"),
        rs.getInt("art_nr"),
        rs.getInt("var_nr"),
        rs.getInt("gebi_nr"),
        rs.getInt("subsys_art_nr"),
        rs.getFloat("soll_menge"),
	    rs.getFloat("akt_menge"),
	    rs.getFloat("miab_menge"),
        rs.getByte("vielfach_kz"),
        rs.getInt("lager_lief_nr"),
        rs.getInt("hier_lfd"))

	val dcMD = RootApp.proxyMD.getDCInfoMap()
  val bbxdLeadTime = RootApp.bbxdLeadTime
	val isSunConForLeadTimeCorr = RootApp.isSunLeadTimeCorr

	/* To do the chaild/dc operations */
	val artGlue = new StockAssignmentArticleGlue()
	val stGlue = new StockAssignStoreGlue()

	def loadAll() = _load("", Nil)
	def load(id: Int) = _load("", List(id)).head

  def save(entity: StockAssignArtDcStEntity) = {}
  def update(entity: StockAssignArtDcStEntity) = {}

	/**
	 * To get the new article entity by giving result set of a specific article.
	 */
  def getArtDcStEntity(artDcStEntyLi: List[ArtDCStoreTreeEntity], con: Connection,
    filter: StockAssignSelectedEntity, totalOrdLi: ListBuffer[StockOrderEntity]): HashMap[ArtVarGeb, StockAssignArticleEntity] = {
    val liResult = new HashMap[ArtVarGeb, StockAssignArticleEntity]
    try {
    	var dcLi = new ListBuffer[Int]()
		var stLi = new ListBuffer[Int]()

		var artAllOrderList = totalOrdLi.groupBy(_.avg)
		/* Get the required master data */
    /* Article master  data Refresh is skipping after De performance issue in STAS*/
		val articleMD = RootApp.proxyMD.getArticleInfoMap(filter.orderDay,null,null,false)
		val storeMD   = RootApp.proxyMD.getStoreInfoMap(filter.orderDay)

		artDcStEntyLi.foreach(artDcStEnty => {
			var artNo = artDcStEnty.avg.artNo
	    var varNo = artDcStEnty.avg.varNo
	    var bundleNo = artDcStEnty.avg.gebNo
	    var storeHielLfd = artDcStEnty.hierLfd
	    var dcSuppNo = artDcStEnty.dcId
	
			/* Prepare the article id, which will be used as unique key */
			var artID = new ArtVarGeb(artNo, varNo, bundleNo)
	
			/* To check for availability of master data */
			if (articleMD.get(artID) != None && dcMD.get(dcSuppNo) != None && storeMD.get(storeHielLfd) != None) {
          val artMDEnty = articleMD.get(artID).get
          val dcMDEnty = dcMD.get(dcSuppNo).get
          val stMDEnty = storeMD.get(storeHielLfd).get
          
          val merchgrp=artMDEnty.merchandiseGroup
	
	          var subSysNo = 0; var wishQty = 0f; var assQty = 0f; var ordnr = 0; var tid = 0;
	          var storeStock = 0
	
	          /* To get the projectArticleId which will be used in inserting a record in ZB_BKZ_VERTEILUNG */
          val projArtId = artMDEnty.projektartikelId
				
	          /* To get the subsystem number, first fetch the sl hierlfd and get the subsys number*/
          val slHierLfdOption = getVLHierLfd(filter.projektID, con)
	          if (slHierLfdOption != None) {
	            subSysNo = getArticleSubSysNo(artNo, varNo, bundleNo, toSqlDate(filter.orderDay), slHierLfdOption.get, con).getOrElse(0)
	          }
	
	          if (liResult.contains(artID)) {
            val artEnty = liResult.get(artID).get
	            if (!dcLi.contains(dcSuppNo)) {
								//create the dc entity here
								dcLi.append(dcSuppNo)
	
								/* Initialize with default values and do the procedure call to get moq and order factor for a new DC */
              val liMoqOrdFact = getMOQAndFactor(artNo, varNo, bundleNo, slHierLfdOption.get, dcSuppNo, con)
								var moq = 1; var orderFactor = false;
	              if (liMoqOrdFact.size >= 2) { moq = liMoqOrdFact(0); orderFactor = (if (liMoqOrdFact(1) == 0) false else true) }
	
							  /* Get the available orders the current DC, and create an entity */
	              val artOrdLi = artAllOrderList.get(artID).getOrElse(new ListBuffer()).filter(_.dcNr == dcSuppNo)
	              //						  val ordLi = getStockOrdersList(filter.projektID, dcSuppNo, filter.deliveryDaySID, artNo, varNo, bundleNo, con)							  
	              artEnty.dcEntities.append(StockAssignDCEntity(dcSuppNo, dcMDEnty.dcName, moq, orderFactor, 0, 0, 0, 0, "1", orderList = artOrdLi))
	            } //end of dc existence check
	
	            if (!stLi.contains(storeHielLfd)) {
								/* New store, so create the store entity here */
								stLi.append(storeHielLfd)
	              var newSt = StockAssignStoreEntity(dcSuppNo, stMDEnty.stNr, false, stMDEnty.stName,
	                wishQty, wishQty, wishQty, wishQty, assQty, assQty, assQty, assQty, (assQty - wishQty), stMDEnty.stHierLfd, -1, -1, -1, 0f)
	              addStore(artEnty, dcSuppNo, newSt)
	
				  var dcEntyOption = getDC(artEnty, dcSuppNo)
	              if (dcEntyOption != None) {
									dcEntyOption.get.orderList.foreach(ordEnty => {
										/* Create the new split entity relation for each dc order of this store */
	                  putOrderStoreSplitEntry(ordEnty.ordNo, SplitEntity(stMDEnty.stHierLfd, assQty, assQty, assQty, assQty, -1, ordEnty.tid), dcSuppNo, artEnty)
									})
	              } //end of none check.																									
	            } else {
								/* To accumulate the assigned qty of a store, as it is existing and having different order number */
	              addAssignedQty(artEnty, dcSuppNo, stMDEnty.stHierLfd, SplitEntity(stMDEnty.stHierLfd, assQty, assQty, assQty, assQty, -1, -1), false, -1)
	            } //end of store creation										
	          } else {
							dcLi.clear(); stLi.clear();
							/* Create a new article entity */
	            var newArtEnty = StockAssignArticleEntity(projArtId, artMDEnty.sgNr, artNo, varNo, artMDEnty.varDescription, bundleNo, subSysNo,
									                 artMDEnty.articleDescription,artMDEnty.sortText, if(artGlue.getsortFullText(artNo, varNo,filter)!=null) artGlue.getsortFullText(artNo, varNo,filter) else "", artMDEnty.sizeText, artMDEnty.cntBundle, 0, 0, 0, 100f, 12f)
                               
	
	            /* Create the new dc for new article */
							dcLi.append(dcSuppNo)
	
							/* Initialize with default values and do the procedure call to get moq and order factor for a new DC */
	            var liMoqOrdFact = getMOQAndFactor(artNo, varNo, bundleNo, slHierLfdOption.get, dcSuppNo, con)
							var moq = 1; var orderFactor = false;
	            if (liMoqOrdFact.size >= 2) { moq = liMoqOrdFact(0); orderFactor = (if (liMoqOrdFact(1) == 0) false else true) }
	
							/* Get the available orders the current DC, and create an entity */
	            val artOrdLi = artAllOrderList.get(artID).getOrElse(new ListBuffer()).filter(_.dcNr == dcSuppNo)
	            //val ordLi = getStockOrdersList(filter.projektID, dcSuppNo, filter.deliveryDaySID, artNo, varNo, bundleNo, con)
				var dcEntyNew = StockAssignDCEntity(dcSuppNo, dcMDEnty.dcName, moq, orderFactor, 0, 0, 0, 0, "1", orderList = artOrdLi)
				newArtEnty.dcEntities.append(dcEntyNew)
	
				/* Create a new store */
	            stLi.append(storeHielLfd)
	            var newSt = StockAssignStoreEntity(dcSuppNo, stMDEnty.stNr, false, stMDEnty.stName,
	              wishQty, wishQty, wishQty, wishQty, assQty, assQty, assQty, assQty, (assQty - wishQty), stMDEnty.stHierLfd, -1, -1, -1, 0f)
				addStore(newArtEnty, dcSuppNo, newSt)
	
	            dcEntyNew.orderList.foreach(ordEnty => {
	            	/* Create the new split entity relation for each dc order of this store */
	            	putOrderStoreSplitEntry(ordEnty.ordNo, SplitEntity(stMDEnty.stHierLfd, assQty, assQty, assQty, assQty, -1, ordEnty.tid), dcSuppNo, newArtEnty)
	            })
	
					liResult += (artID -> newArtEnty)
	          } //end of article check

				} else log.error("Master data is missing for any one of these Art ID:" + artID + " DC:" + dcSuppNo + " Store:" + storeHielLfd)
			})

  	} catch {
  		case e: Exception => log.error(" Unable to create new stockAssignArticleEntity" ,e)
  	} finally {
  		//log.info("")  	
  	}

  	liResult
  } //end of getArtDcStEntity	

  /**
   * To get the list of StockAssign Article Entity(Including dc and store) based on the newly selected articles
   */
  def getNewArtDcStList(newArtParam: List[StockAssignAddArtEntity], filter: StockAssignSelectedEntity, con: Connection): HashMap[ArtVarGeb, StockAssignArticleEntity] = {

    var liResult = new HashMap[ArtVarGeb, StockAssignArticleEntity]
    try {
      /* Null and existence check */
      if (newArtParam != null && newArtParam.nonEmpty) {
        /* Get the art, dc, st info from in memory data */
        /* Article DC St master  data Refresh is skipping after De performance issue in STAS*/
        var artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filter.orderDay, null, false)

        val filterCriteria = (ele: ArtDCStoreTreeEntity) => {
          (filter.selDC != null && filter.selDC.nonEmpty) match {
            case true => {
              (ele.projStatus.equalsIgnoreCase("IWO") && ele.projId == filter.projektID && ele.bkCode <= 2 &&
                (filter.orderDay.compareTo(ele.fromDt) >= 0 && filter.orderDay.compareTo(ele.toDt) <= 0) && (ele.dcId == filter.selDC.toInt))
            }
            case false => {
              (ele.projStatus.equalsIgnoreCase("IWO") && ele.projId == filter.projektID && ele.bkCode <= 2 &&
                (filter.orderDay.compareTo(ele.fromDt) >= 0 && filter.orderDay.compareTo(ele.toDt) <= 0))
            }
          }
        }
        var mdResult = artDcStInfoMap.filter(ele => filterCriteria(ele))

        /* Get the list of total orders available */
        var totalOrdLi = getAllStockOrdersList(toSqlDate(filter.orderDay), filter.projektID, toSqlDate(filter.deliveryDaySID), filter, con)

        /** Loop through each new art param */
        newArtParam.foreach(newParam => {
          var artID = ArtVarGeb(newParam.articleNumber, newParam.variantNumber, newParam.gebiNumber)
          var li = mdResult.filter(artDcStTreeTnty => { artDcStTreeTnty.avg.equals(artID) })
          if (li.size > 0) {
            var newArtDcSt = getArtDcStEntity(li, con, filter, totalOrdLi).values.toList
            if (newArtDcSt != null && newArtDcSt.size > 0) liResult += (artID -> newArtDcSt(0))
          } else {
            log.info("For article:" + artID + " there is no data ")
          }
        })

        /* The following operations are handled here 
			 * 1. Set the distributed orders list even though they are not selected, to know whether the distribution exists in DB for given order 
			 * 2. Filter the DC order list, only selected orders will be the part of dc entity orderList attribute */
        liResult.values.foreach(artEnty => {
          artEnty.dcEntities.foreach(dcEnty => {
            dcEnty.distOrderNos_=(dcEnty.ordStMap.keys.toList)
            dcEnty.orderList.foreach(ordEnt => {
              if (ordEnt.delDate.compareTo(filter.delDayDc.get) <= 0) ordEnt.isSelected_=(true)
            })
          })
        })

        /* To check the status of the stock orders availability
         * and update the dc entities */
        val lstFutOrders = getAllFutureOrderStatus(filter.projektID, toSqlDate(filter.orderDay), toSqlDate(filter.delDayDc.get), toSqlDate(filter.deliveryDaySID),filter.puar, con)

        /* 
         * QC_20892 fix - To set the + symbol if any future orders exists */
        //setAvailableFutureOrderStatus(filter.projektID, toSqlDate(filter.orderDay), toSqlDate(filter.delDayDc.get), toSqlDate(filter.deliveryDaySID), liResult, lstFutOrders, con)
        liResult.foreach(ele => {
          /* For each DC entity*/
          ele._2.dcEntities.toList.foreach(dcEle => {
            /* If the future order is not available in the existing selected orders then assign the + symbol */
            val plusEntity = lstFutOrders.filter(a => a.avg == ArtVarGeb(ele._2.artNo, ele._2.varNo, ele._2.bundleNo) && a.dcSuppNo == dcEle.dcno)
            (plusEntity.size > 0) match { case true => dcEle.canSelAddlStock_=(true); case false => /*Do nothing */ }
          })
        })
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getNewArtDcStList is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getNewArtDcStList is failed:" ,e)
        throw e
      }
    } finally {
      //if (con != null) con.close()
    } //end of try

    liResult
  } //end of loadOrderReportsParam

//  IM21975306 - negative pending GI issue
  def getRefreshArticleData(level: String, params: StockAssignSelectedEntity, saEnty: StockAssignArticleEntity = null): Boolean = {
    val con = RootApp.datasource.getConnection()
    var totalOrdLi: ListBuffer[StockOrderEntity] = new ListBuffer[StockOrderEntity]()
   
    var artEntySum = 0f
    try {

      var artAllOrderList = {
        if (params != null) {
          totalOrdLi = getAllStockOrders4Article(toSqlDate(params.orderDay), params.projektID, toSqlDate(params.deliveryDaySID),saEnty.avg, params, con)
        }
        totalOrdLi.groupBy(_.avg)
      }
      if (saEnty != null) {

       
        var ordList = saEnty.dcEntities.flatMap { _.orderList }.filter { _.isSelected == true }
        var ordNumList = ordList.map(_.ordNo)
        
        var reqOrdLi = artAllOrderList.get(new ArtVarGeb(saEnty.artNo, saEnty.varNo, saEnty.bundleNo)).getOrElse(new ListBuffer()).filter(ele => ordNumList.contains(ele.ordNo))
        
        artEntySum = saEnty.remQty + saEnty.dcEntities.foldLeft(0f)(_ + _._assQty)
        def getMoq(dcNr: Int): (Float, Boolean) = {
          saEnty.dcEntities.filter(_.dcno == dcNr).headOption match {
            case Some(x) => (x.moq, x.orderFactor)
            case _       => (1f, true)
          }
        }
        
        var arlAllOrdSum = reqOrdLi.map(ele=> {val moqInfo = getMoq(ele.dcNr);UFMUtils.roundQtyToMoqBasedonPerc(ele.remStock(), moqInfo._1, moqInfo._2, saEnty.reqPerc)}).foldLeft(0f)(_ + _)
        if (artEntySum == arlAllOrdSum) true else false

      } else false

    } catch {
      case t: Throwable =>
        t.printStackTrace()// TODO: handle error
        false 
    } finally {
      if (con != null) con.close()
    }
  }

  def getAllStockOrders4Article(orderDate: java.sql.Date, prjID: Int, storeDelDate: java.sql.Date, avg:ArtVarGeb, params: StockAssignSelectedEntity, con: Connection): ListBuffer[StockOrderEntity] = {
      var OrderEntLi = new ListBuffer[StockOrderEntity]()
       val finalStockOrders4artQuery  = avlStockOrders4artQuery + getClause(params.puar)
        try {
            val stmt = con.prepareStatement(finalStockOrders4artQuery.toString())

   
            val slHierNo = getVLHierLfd(prjID, con).get
            /* set the input values */
            stmt.setDate(1, orderDate)
            stmt.setDate(2, orderDate)
            stmt.setInt(3, prjID)
            stmt.setInt(4, slHierNo)
            stmt.setDate(5, storeDelDate)
            stmt.setString(6, RootAppConstants.STOC_TYP)
            stmt.setString(7, RootAppConstants.STATUS_EXP)
            stmt.setInt(8, avg.artNo)
            stmt.setInt(9, avg.varNo)
            stmt.setInt(10, avg.gebNo)


            log.debug(" Query for getStockOrdersList:" + finalStockOrders4artQuery)
      val rs = stmt.executeQuery()
            while (rs.next()) {
                val artNr = rs.getInt("artNr")
                val varNr = rs.getInt("varNr")
                val gebiNr = rs.getInt("gebiNr")
                val dcNr = rs.getInt("dcNr")
                val vlHLfd = rs.getInt("vlHLfd")
                val vorbestArtId = rs.getInt("vorbestArtId")
                val tid = rs.getInt("tid")
                val orderNo   = rs.getInt("orderNo")
                val orderDate = rs.getDate("orderDate")
                val delDate = toUtilDate(rs.getDate("delDate"))
                val supplNo = rs.getInt("supplNo")
                val ordQty  =  rs.getFloat("ordQty")
                var recQty  =  rs.getFloat("recQty")
                if (rs.wasNull()) recQty = Float.NaN
                var wa_menge = rs.getFloat("wa_menge")
                //if (rs.wasNull()) ufmStock = Float.NaN
                val distQty = rs.getFloat("distQty")
                val nnbp    = rs.getFloat("nnek_eur")
                val ordArtId = rs.getInt("ordArtId")

        /* To create an existing order entity, which will be added to the DC */
           
        val enty=     StockOrderEntity(ArtVarGeb(artNr, varNr, gebiNr), dcNr, vlHLfd, vorbestArtId, tid, orderNo, delDate, supplNo, ordQty, recQty, distQty, nnbp, ordArtId, false)
        enty._giQty=wa_menge
                OrderEntLi.append(enty)
      } //end of while
            log.debug("getStockOrdersList :" + OrderEntLi)
            if (rs != null) rs.close()
        } catch {
            case e: Exception => log.error("" + e.printStackTrace())
        } finally {
      log.debug(" Pams for getStockOrdersList:" + " prjID:" + prjID + " storeDelDate:" + storeDelDate)
          log.debug(" No of stock orders fetched from DB: " + OrderEntLi.size)
        }
        OrderEntLi
    
  }
  def getCuttOffTimes(puar: Int): ListBuffer[String] = {
    val result = new ListBuffer[String]
    val con = RootApp.datasource.getConnection()
    var storePrst: PreparedStatement = null
    var isStoreExistPrst: PreparedStatement = null

    var rs: java.sql.ResultSet = null
    var isRs: java.sql.ResultSet = null
    try {

      storePrst = con.prepareStatement(cutOffTimeWithOutStoreExceQuery.toString())

      storePrst.setInt(1, puar)

      rs = storePrst.executeQuery()

      while (rs.next()) {
        val cutOffTime1 = rs.getString("cutOffTime1")
        val cutOffTime2 = rs.getString("cutOffTime2")

        result.append(cutOffTime1)
        result.append(cutOffTime2)

      } // end of outer while 
    } catch {
      case sqlE: SQLException => {
        log.error("getCuttOffTimes() failed:" + sqlE.printStackTrace())
        //throw sqlE
      }
      case e: Exception => {
        log.error("getCuttOffTimes() failed:" + e.printStackTrace())
      }
      //throw e
    } finally {
      if (isRs != null) isRs.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
      if (storePrst != null) storePrst.close()
      if (isStoreExistPrst != null) isStoreExistPrst.close()
    }

    result
  } // end of getCuttOffTimes 
  
  
  /**
   * To get the list of StockAssignDCEntity (Including dc and store) based on the given filter criteria
   */
  def getArtDcStList(params: StockAssignSelectedEntity, saEnty: StockAssignArticleEntity = null,exartStr:String=null,isAutoExchange:Boolean=false,isFromBBD:Boolean = false): HashMap[ArtVarGeb, StockAssignArticleEntity] = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} getArtDcStList STAS process started."); val startTime = getLogTime
    var con:Connection = null
   /* var inMemArtData=new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    if(params!=null&&params.delDayDc.get!=None){
     inMemArtData = RootApp.proxyMD.getArticleInfoMap(params.delDayDc.get)
    }*/
    
    // To log the missing Article/DC/Store information from in-memory
    val missingArticles = ListBuffer[String]()
    val missingDCs = ListBuffer[Int]()
    val missingStores = ListBuffer[Int]()
    val boxDisplay = RootApp.sqsBoxCap(params.puar.toInt).equalsIgnoreCase("1")
    log.info(s"${RootAppConstants.TRANS_BEGIN} getArtDcStList STAS Inmemory process started."); val startTime1 = getLogTime
    /* masterdata Refresh is skipping after De performance issue in STAS*/
    val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(params.orderDay,null, false)
    val articleMD = RootApp.proxyMD.getArticleInfoMap(params.orderDay,null,null,false)          
    val storeMD = RootApp.proxyMD.getStoreInfoMap(params.orderDay)
          
    log.info(s"${RootAppConstants.TRANS_END} getArtDcStList STAS Inmemory Ended."+ getLogDuration(startTime1))
      val filterCriteria = (ele: ArtDCStoreTreeEntity) => {
        (ele.projStatus.equalsIgnoreCase("IWO") && ele.projId == params.projektID && ele.bkCode <= 2 &&
          (params.orderDay.compareTo(ele.fromDt) >= 0 && params.orderDay.compareTo(ele.toDt) <= 0))

      }
    /*  if(inMemArtData!=null)
    log.debug(inMemArtData.keys.toList.toString)*/
    var liResult = new HashMap[ArtVarGeb, StockAssignArticleEntity]
    try {
      
     val mdResult = artDcStInfoMap.filter(ele => filterCriteria(ele))
      con=RootApp.datasource.getConnection()
	  /*
	   * As a part of IM20769869, commented to avoid the creation of missing references
	   * if(params!=null && !artGlue.doInsertMissingOrderReferences(con, params)) liResult
	   */
      if (params != null) liResult

      /* Prepare the query by taking the selected input and given art enty if any */
      val artDcStQuery = getArticleFilterQuery(params, saEnty,exartStr)
      var totalOrdLi: ListBuffer[StockOrderEntity] = new ListBuffer[StockOrderEntity]()
      var artAllOrderList = {
        if (params != null) {
          totalOrdLi = getAllStockOrdersList(toSqlDate(params.orderDay), params.projektID, toSqlDate(params.deliveryDaySID), params, con,isAutoExchange,isFromBBD,exartStr)
        }
        totalOrdLi.groupBy(_.avg)
      }
     
      log.debug("Query for Article DC and Store Info:" + artDcStQuery)

      (artDcStQuery == null || artDcStQuery.trim().equals("")) match {
        case true => /* Do nothig */
        case false => {
          log.info(s"${RootAppConstants.TRANS_BEGIN} STAS getArtDcStList Database call  process started."); val startTime2 = getLogTime
          val stmnt = con.prepareStatement(artDcStQuery)
          /* To set parameters to prepared statement of the where clause based on the selected filter values */
          setParamToPstmt(stmnt,params)
          val rs = stmnt.executeQuery()
          log.info(s"${RootAppConstants.TRANS_END} STAS getArtDcStList Database call  process ended."+ getLogDuration(startTime2))
          var dcLi = new ListBuffer[Int]()
          var stLi = new ListBuffer[Int]()

          log.info(s"${RootAppConstants.TRANS_BEGIN} STAS dataprepration process started."); val startTime3 = getLogTime
          while (rs.next()) {
            var projArtId = rs.getInt("projArtId")         
            var artNo = rs.getInt("art_nr")
            var varNo = rs.getInt("var_nr")
            var bundleNo = rs.getInt("gebi_nr")
            var subSysNo = rs.getInt("subsys_art_nr")
            //var orderNo      = rs.getInt("bestell_nr")//@tobedone

            var wishQty1 = rs.getFloat("soll_menge_1")
            var wishQty2 = rs.getFloat("soll_menge_2")
            var wishQty3 = rs.getFloat("soll_menge_3")
            var wishQty4 = rs.getFloat("soll_menge_4")

            var assQty1 = rs.getFloat("akt_menge_1")
            var assQty2 = rs.getFloat("akt_menge_2")
            var assQty3 = rs.getFloat("akt_menge_3")
            var assQty4 = rs.getFloat("akt_menge_4")

            var moq = rs.getFloat("miab_menge")
            var orderFactor = if (rs.getByte("vielfach_kz") == 0) false else true
            var dcSuppNo = rs.getInt("lager_lief_nr")
            var storeHielLfd = rs.getInt("hier_lfd")
            var tid = rs.getInt("tid")
            var tid_lief = rs.getInt("tid_lief")
            var store_fixed = (if (rs.getInt("verteil_kz") == 1) true else false)

            var vorbestArtXdId = rs.getInt("vorbest_art_xd_id")
            var isDistributed = (if (rs.getInt("verteilt") == 1) true else false)
            var stOrdArtId = rs.getInt("stOrdArtId")

            var storeOrdNum = rs.getLong("storeOrdNum")
            var IBC_kz=if(rs.getInt("IBC_KZ")==1)true else false
            var storeStock = 0f// value will be set at display time for each art-DC StorePanel

            /* Prepare the article id, which will be used as unique key */
            var artID = new ArtVarGeb(artNo, varNo, bundleNo)
            if (articleMD.get(artID) != None) {
            var artMDEnty = articleMD.get(artID).get
              if (dcMD.get(dcSuppNo) != None) {
            var dcMDEnty = dcMD.get(dcSuppNo).get
                if (storeMD.get(storeHielLfd) != None) {
            var stMDEnty = storeMD.get(storeHielLfd).get

            var reqOrdLi = artAllOrderList.get(artID).getOrElse(new ListBuffer()).filter(_.tid == tid_lief)
            var ordNo = -1
            if (reqOrdLi.size > 0) {
              ordNo = reqOrdLi(0).ordNo
            }

            if (liResult.contains(artID)) {
              var artEnty = liResult.get(artID).get
              if (!dcLi.contains(dcSuppNo)) {
                /* create the dc entity here */
                dcLi.append(dcSuppNo)
                /* Get the available orders for current DC */
                val artOrdLi = artAllOrderList.get(artID).getOrElse(new ListBuffer()).filter(_.dcNr == dcSuppNo)
                //						val ordLi = getStockOrdersList(params.projektID, dcSuppNo, params.deliveryDaySID, artNo, varNo, bundleNo, con)
                val dcEnty = StockAssignDCEntity(dcSuppNo, dcMDEnty.dcName, moq, orderFactor, 0, 0, 0, 0, "1", orderList = artOrdLi)
                dcEnty.kgPiece = artEnty.kgPiece
                artEnty.dcEntities.append(dcEnty)
              }

              if (!stLi.contains(storeHielLfd)) {
                /* create the st entity here */
                stLi.append(storeHielLfd)
                val newSt = StockAssignStoreEntity(dcSuppNo, stMDEnty.stNr, store_fixed, stMDEnty.stName, wishQty1, wishQty2, wishQty3, wishQty4,
                  assQty1, assQty2, assQty3, assQty4, ((assQty1 + assQty2 + assQty3 + assQty4) - (wishQty1 + wishQty2 + wishQty3 + wishQty4)), stMDEnty.stHierLfd, tid, tid_lief, stOrdArtId, storeStock)
                newSt.storeOrdNum_=(storeOrdNum) //1EGT97604- Implementation of an article exchange functionality
                val sprrStatusOption = mdResult.filter(ele => (ele.avg == artID & ele.hierLfd == stMDEnty.stHierLfd & ele.dcId == dcSuppNo)).headOption
                (sprrStatusOption != None) match { case true => newSt.sperrStatus = sprrStatusOption.get.bkCode; case false => }
                addStore(artEnty, dcSuppNo, newSt)

                /* Create a split entity of this store and place it in ordStMap map */
                putOrderStoreSplitEntry(ordNo, SplitEntity(stMDEnty.stHierLfd, assQty1, assQty2, assQty3, assQty4, tid, tid_lief), dcSuppNo, artEnty)
              } else {
                /* To accumulate the assigned qty of a store, as it is existing and having different order number */
                addAssignedQty(artEnty, dcSuppNo, stMDEnty.stHierLfd, SplitEntity(stMDEnty.stHierLfd, assQty1, assQty2, assQty3, assQty4, tid, tid_lief), store_fixed, stOrdArtId)

                /* Another store with different order, Create a split entity of this store and place it in ordStMap map of that DC */
                putOrderStoreSplitEntry(ordNo, SplitEntity(stMDEnty.stHierLfd, assQty1, assQty2, assQty3, assQty4, tid, tid_lief), dcSuppNo, artEnty)
              }
            } else {
              /* As this is a new article, clear the existing lists first */
              dcLi.clear(); stLi.clear();

              /* Create a new article entity */
              val newArtEnty = StockAssignArticleEntity(projArtId, artMDEnty.sgNr, artNo, varNo, artMDEnty.varDescription, bundleNo, subSysNo,
                artMDEnty.articleDescription,artMDEnty.sortText, if(artGlue.getsortFullText(artNo, varNo,params) !=null) artGlue.getsortFullText(artNo, varNo,params) else "", artMDEnty.sizeText, artMDEnty.cntBundle, 0, 0, 0, 0f, 12f, tid)
                  newArtEnty.setIBCheck_=(IBC_kz)
                   newArtEnty.merchGrp=(artMDEnty.merchandiseGroup)
                   newArtEnty.kgPiece = articleMD.get(artID).get.kgpiece
                   newArtEnty.boxDisplay = if(boxDisplay) true else false
                   
              /* Create the new dc for new article */
              dcLi.append(dcSuppNo)

              /* Get the available orders for current DC */
              val artOrd = artAllOrderList.get(artID).getOrElse(new ListBuffer())
              var artOrdLi = artOrd.filter(_.dcNr == dcSuppNo)
              //					val ordLi = getStockOrdersList(params.projektID, dcSuppNo, params.deliveryDaySID, artNo, varNo, bundleNo, con)											
              var newDcEnty = StockAssignDCEntity(dcSuppNo, dcMDEnty.dcName, moq, orderFactor, 0, 0, 0, 0, "1", orderList = artOrdLi)
              newDcEnty.kgPiece = newArtEnty.kgPiece
              newArtEnty.dcEntities.append(newDcEnty)

              /* Create the new store for new article */
              stLi.append(storeHielLfd)
              val newSt = new StockAssignStoreEntity(dcSuppNo, stMDEnty.stNr, store_fixed, stMDEnty.stName, wishQty1, wishQty2, wishQty3, wishQty4,
                assQty1, assQty2, assQty3, assQty4, ((assQty1 + assQty2 + assQty3 + assQty4) - (wishQty1 + wishQty2 + wishQty3 + wishQty4)), stMDEnty.stHierLfd, tid, tid_lief, stOrdArtId, storeStock)

              newSt.storeOrdNum_=(storeOrdNum) //1EGT97604- Implementation of an article exchange functionality
              val sprrStatusOption = mdResult.filter(ele => (ele.avg == artID & ele.hierLfd == stMDEnty.stHierLfd & ele.dcId == dcSuppNo)).headOption
              (sprrStatusOption != None) match { case true => newSt.sperrStatus = sprrStatusOption.get.bkCode; case false => }

              addStore(newArtEnty, dcSuppNo, newSt)

              /* Create a split entity of this store and place it in ordStMap map */
              putOrderStoreSplitEntry(ordNo, SplitEntity(stMDEnty.stHierLfd, assQty1, assQty2, assQty3, assQty4, tid, tid_lief), dcSuppNo, newArtEnty)

              liResult += (artID -> newArtEnty)
            } //end of article existence check.				

            /* Set the selection status of an order for an order of a particular DC */
            if (ordNo != -1 && isDistributed == true) {
              var reqDcEnty = liResult.get(artID).get.dcEntities.find(dc => (dc.dcno == dcSuppNo))
              if (reqDcEnty != None) {
                var reqOrder = reqDcEnty.get.orderList.find(reqOrd => reqOrd.ordNo == ordNo)
                if (reqOrder != None && reqOrder.get.isSelected == false)
                  reqOrder.get.isSelected_=(true)
              } //dc existence check.
            } //end of order existence check.

                } else missingStores.+=(storeHielLfd)
              } else missingDCs.+=(dcSuppNo)
            } else missingArticles.+=(artID.toString())

          } //end of while
         log.info(s"${RootAppConstants.TRANS_END} STAS dataprepration process ended."+ getLogDuration(startTime3))
          if (rs != null) rs.close()
        /*do save operations if GR orders found after NR (UFM-437)*/
          log.info(s"${RootAppConstants.TRANS_BEGIN} STAS GR orders Adding if not selected by NR process started."); val startTime4 = getLogTime
          liResult.values.foreach(artEnty => {
            artEnty.dcEntities.foreach(dcEnty => {
              if (dcEnty.orderList.filter(ordInAll => (!ordInAll.phyQty.isNaN && !ordInAll.isSelected)).length > 0) {
                dcEnty.orderList.foreach(orders => if (!orders.phyQty.isNaN && !orders.isSelected) {
                  orders.isSelected_=(true)
                  orders.changeType_=(StateChangeType.ADD)
                  dcEnty.ordStMap.+=(orders.ordNo -> getSplitEntitesForNewOrder(dcEnty, orders))
                })
                artEnty.setChangeType(StateChangeType.UPDATE)
                doSync(liResult.get(artEnty.avg).to[ListBuffer], params)
              }
            })
          })
          
          log.info(s"${RootAppConstants.TRANS_END} STAS GR orders Adding if not selected by NR process ended."+ getLogDuration(startTime4)) 
          /* The following operations are handled here 
			 * 1. Set the distributed orders list even though they are not selected, to know whether the distribution exists in DB for given order 
			 * 2. Filter the DC order list, only selected orders will be the part of dc entity orderList attribute */
          liResult.values.foreach(artEnty => {
            artEnty.dcEntities.foreach(dcEnty => {
              dcEnty.distOrderNos_=(dcEnty.ordStMap.keys.toList)

              /* To set the plus symbol if some orders are available for selection 
	    		 * orgNoOfOders filter will do the following 
	    		 * 1. If the order exists in map, we should consider (Or)
	    		 * 2. If RemStock grater than zero and the order is not exists in map, we should consider 
	    		 * all other should not be considered */
              val orgNoOfOrders = dcEnty.orderList.filter(ordInAll => {
                val isOrdExistsInMap = isOrderExistsInOrdStMap(ordInAll.ordNo, dcEnty)
                (isOrdExistsInMap || (ordInAll.remStock() > 0 && !isOrdExistsInMap))
              }).size

              val selOrds = dcEnty.orderList.filter(ele => ele.isSelected)
              dcEnty.orderList_=(selOrds)
              if (orgNoOfOrders > selOrds.size) dcEnty.canSelAddlStock_=(true)
            })
          })

          val lstFutOrders = getAllFutureOrderStatus(params.projektID, toSqlDate(params.orderDay), toSqlDate(params.delDayDc.get), toSqlDate(params.deliveryDaySID), params.puar, con)
          /* To check the status of the stock orders availability and update the dc entities with + symbol if required */
          setAvailableFutureOrderStatus(params.projektID, toSqlDate(params.orderDay), toSqlDate(params.delDayDc.get), toSqlDate(params.deliveryDaySID), liResult, lstFutOrders, params.puar, con)
        } //end of qry check.
      } //end of match 
      if (missingStores.size > 0) log.error("The Store hier_lfd(s)  " + missingStores.distinct.mkString(", ") + " was preparred by Night run but not found in the In-memory stores list, so Stock Assignment entity preparation is skiped for this store")
      if (missingDCs.size > 0) log.error("The DC(s) " + missingDCs.distinct.mkString(", ") + " was preparred by Night run but not found in the In-memory DC list, so Stock Assignment entity preparation is skiped for this DC")
      if (missingArticles.size > 0) log.error("The Article(s) " + missingArticles.distinct.mkString(", ") + " was preparred by Night run but not found in the In-memory articles list, so Stock Assignment entity preparation is skiped for this article")
    } catch {
      case sqlE: SQLException => {
        log.error("getArtDcStList for a given filter criteria is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getArtDcStList for a given filter criteria is failed:" ,e)
        throw e
      }
    } finally {
      if (con != null) con.close()
      log.info(s"${RootAppConstants.TRANS_END} getArtDcStList STAS process ended."+ getLogDuration(startTime))
    } //end of try

    liResult
  } //end of getArtDcStList

 def getSplitEntitesForNewOrder(dcEnty: StockAssignDCEntity, orderEnty: StockOrderEntity): ListBuffer[SplitEntity] = {
    /* To get the list of split entities, of stores which are available in that DC 
     * with zero assigned quantities */
    var lbNewSplitEnty = new ListBuffer[SplitEntity]()

    /* The tid of order entity will become tid_lief of split entity, that is distribution record 2nd table.*/
    if (isOrderExistsInMap(dcEnty, orderEnty)) {
      dcEnty.stEntities.foreach(stEnty => {
        var existSpEntyOption = getExistingSplit(stEnty.hier_lfd, dcEnty, orderEnty)
        if (existSpEntyOption != None) {
          var existSpEnty = existSpEntyOption.get
          /* To get the existing tid of a record, we fetched from ordStMap */
          lbNewSplitEnty.append(SplitEntity(stEnty.hier_lfd, 0f, 0f, 0f, 0f, existSpEnty.tid, orderEnty.tid))
        } else {
          lbNewSplitEnty.append(SplitEntity(stEnty.hier_lfd, 0f, 0f, 0f, 0f, -1, orderEnty.tid))
        }
      })
    } else {
      dcEnty.stEntities.foreach(stEnty => { lbNewSplitEnty.append(SplitEntity(stEnty.hier_lfd, 0f, 0f, 0f, 0f, -1, orderEnty.tid)) })
    } //end of existing order in ordStMap check.

    lbNewSplitEnty
  } //end of getSplitEntitesForNewOrder
  def isOrderExistsInMap(dcEnty: StockAssignDCEntity, orderEnty: StockOrderEntity): Boolean = dcEnty.ordStMap.get(orderEnty.ordNo) != None

  def getExistingSplit(stHierLfd: Int, dcEnty: StockAssignDCEntity, orderEnty: StockOrderEntity): Option[SplitEntity] = {
    var existSpEnty: Option[SplitEntity] = None
    existSpEnty = dcEnty.ordStMap.get(orderEnty.ordNo).get.find(_.storeId == stHierLfd)
    existSpEnty
  }

	/**
   * To check whether the given order is present in Order Store Relation Map.
   */
  def isOrderExistsInOrdStMap(ordNo: Int, dcEnty: StockAssignDCEntity): Boolean = {
    dcEnty.ordStMap.get(ordNo).getOrElse(new ListBuffer()).size > 0
  }

	/**
	 * To capture the order store map entry of a DC.
	 */
  def putOrderStoreSplitEntry(orderNo: Int, splitEnty: SplitEntity, dcNo: Int, artEnty: StockAssignArticleEntity): Unit = {
    /* Develop the order store map for a DC */
    var dcEntyOption = getDC(artEnty, dcNo)
    if (dcEntyOption != None) {
      var dcEnty = dcEntyOption.get
			var splitEntyLb = dcEnty.ordStMap.get(orderNo)
      if (splitEntyLb == None) {
				var lbSpliEnty = new ListBuffer[SplitEntity]()
				lbSpliEnty.append(splitEnty)
				dcEnty.ordStMap.put(orderNo, lbSpliEnty)
		  } else {
			  splitEntyLb.get.append(splitEnty)
		  }
    } //end of DC existence check.	
  } //end of putOrderStoreMap

	/**
	 * To get the required StockAssignDCEntity
	 */
	def getDC(artEnty: StockAssignArticleEntity, dcNo: Int): Option[StockAssignDCEntity] = {
    var result: Option[StockAssignDCEntity] = None
		val reqDC = artEnty.dcEntities.filter(_.dcno == dcNo)
    if (reqDC.length > 0) result = Some(reqDC(0))
		result
  } //end of getDC

	/**
	 * To get the required StockAssignStoreEntity
	 */
	def getStore(dcEnty: StockAssignDCEntity, stNo: Int): Option[StockAssignStoreEntity] = {
    var result: Option[StockAssignStoreEntity] = None
		val reqSt = dcEnty.stEntities.filter(_.hier_lfd == stNo)
    if (reqSt.length > 0) result = Some(reqSt(0))
		result
  } //end of getDC

	/**
	 * To add the given store entity to the given dc.
	 */
	def addStore(artEnty: StockAssignArticleEntity, dcNo: Int, stEnty: StockAssignStoreEntity) = {
		var dcEntyOption = getDC(artEnty, dcNo)
    if (dcEntyOption != None) {
			dcEntyOption.get.stEntities.append(stEnty)
    }
  } //end of addStore

	/**
	 * To add the assigned quantity of a store, this will happen when the same store is having different orders
	 */
  def addAssignedQty(artEnty: StockAssignArticleEntity, dcNo: Int, stNo: Int, splitEnty: SplitEntity, isFixedStore: Boolean, stOrdArtId: Int): Unit = {
		var dcEntyOption = getDC(artEnty, dcNo)
    if (dcEntyOption != None) {
			var stEntyOption = getStore(dcEntyOption.get, stNo)
      if (stEntyOption != None) {
				var stEnty = stEntyOption.get
				stEnty._assQty1_=(stEnty._assQty1 + splitEnty.dist1)
				stEnty._assQty2_=(stEnty._assQty2 + splitEnty.dist2)
				stEnty._assQty3_=(stEnty._assQty3 + splitEnty.dist3)
				stEnty._assQty4_=(stEnty._assQty4 + splitEnty.dist4)

				/* To set the store fixed status if any */
        if (!stEnty.fixed) stEnty.fixed_=(isFixedStore)

        if (stEnty.stOrdArtId == 0 || stEnty.stOrdArtId == -1) stEnty.stOrdArtId = stOrdArtId
      } //end of stEnty check.
    } //end of dcEnty check.					
  } //end of getDC

	/**
   * To do the data sync operation of a given list of articles
   */
  def doSync(liArts: ListBuffer[StockAssignArticleEntity], filter: StockAssignSelectedEntity): Boolean = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} STAS doSync process started.")
		var isSuccess = false

		val con = RootApp.datasource.getConnection()
    var stOrdPstmt: PreparedStatement = null
		var storeOrdNum = 0L
    var stOrdNumQuery = ""
		try {
      /* To maintain the sync operation of a save in a single transaction */
      con.setAutoCommit(false)

			/* 1EGT97604: set the store Order Number */
			/*QC19847 : Not to generate store order number from the application.It will be handled in DB export process*/
		//	setStoreOrdNum (liArts, filter ,con )

      for (artEnty <- liArts) {
				/* Loop through the article list, get the change type */
        val changeType = artEnty.getChangeType
        changeType match {
          case StateChangeType.UPDATE => {
            log.debug(artEnty.avg + "  UPDATED " + artEnty.getChangeType)
            if (artGlue.doArticleUpdation(artEnty, filter, con)) {
							log.debug("Artile:" + artEnty.avg + " is updated/distributed successfully")
						} else {
							log.debug("Artile:" + artEnty.avg + " update/distribution is not done")
            }
          } //end of UPDATE status operation.

          case StateChangeType.ADD => {
            log.debug(artEnty.avg + "  ADDED " + artEnty.getChangeType)
            // New data modal adaption by Redesign
            //if(artGlue.insertArticleLegacy(artEnty, filter, con)) {
            if (artGlue.insertArticle(artEnty, filter, con)) {
							log.debug("Artile:" + artEnty.avg + " is inserted successfully")
						} else {
							log.debug("Artile:" + artEnty.avg + " is insertion is not done")
						}
          } //end of ADD status operation.			

					case _ => //log.debug("Nothing to do any sync operation with this change type:" + changeType)					
        } //end of match case
      } //end of parent loop

			/* Commit the total transaction */
			con.commit()
			isSuccess = true
    } catch {
      case e: Exception => {
				isSuccess = false
				log.error("Data sync operation of Articles is failed:" ,e)
				con.rollback()
				throw e
			}
    } finally {
			/* do finally operations */
			if (con != null) con.close()
			if (stOrdPstmt != null) stOrdPstmt.close()
      log.info(s"${RootAppConstants.TRANS_BEGIN} STAS doSync process ended.")
    } //end of try

  	isSuccess
  } //end of doSync

  /*
	 * 1EGT97604- Implementation of an article exchange functionality
	 * Get the store order number for each store and article combinatiob at  transaction level 
	 */
  def setStoreOrdNum(liArts: ListBuffer[StockAssignArticleEntity], filter: StockAssignSelectedEntity, con: Connection): Unit = {

    var stOrdPstmt: PreparedStatement = null
    var storeOrdNum = 0L
    var stOrdNumQuery = ""

    try {
      stOrdNumQuery = "select " + filter.getExArtWhereClause + " +  " + storeOrdNumberQuery + " from dual "
      log.debug(" stOrdNumQuery:" + stOrdNumQuery)
      stOrdPstmt = con.prepareStatement(stOrdNumQuery)
      var hmSHlfdStorOrdNr = new HashMap[Int, Long]
      liArts.foreach(artEle => {
        artEle.dcEntities.foreach(dcEle => {
          dcEle.stEntities.foreach(stEle => {
            if ((artEle.getChangeType().toString().equalsIgnoreCase("UPDATE") && (stEle.wishQty1 > 0f || stEle.assQty1 > 0f) && stEle.storeOrdNum <= 0L)
              || (artEle.getChangeType().toString().equalsIgnoreCase("ADD") && (stEle.wishQty1 > 0f || stEle.assQty1 > 0f))) {

              /**
               * In one transaction, For multiple article  will get  same store order number for the same store and dc combination
               * If storeOrdNr not exists then read a single unique store order number for  a combination of store hier lfd and dcNr
               */
              val stOrdNr = hmSHlfdStorOrdNr.get(stEle.hier_lfd + dcEle.dcno).getOrElse(None)

              if (stOrdNr != None) {
                stEle.storeOrdNum_=(stOrdNr.asInstanceOf[Long])
              } else {
                stOrdPstmt.setDate(1, DateUtil.toSqlDate(filter.orderDay)) //pi_bestell_dat 
                stOrdPstmt.setInt(2, RootApp.vl_HierLfd) //pi_hier_lfd_vl
                stOrdPstmt.setInt(3, stEle.hier_lfd) //pi_hier_lfd_markt	
                stOrdPstmt.setInt(4, filter.puar) //eksg
                stOrdPstmt.setDate(5, DateUtil.toSqlDate(DateUtil.getDate(filter.deliveryDaySID))) //pi_liefer_dat
                stOrdPstmt.setInt(6, dcEle.dcno) //l_lager_lief_nr

                val rs = stOrdPstmt.executeQuery()
                while (rs.next()) {
                  storeOrdNum = rs.getLong("storeOrdNum")
                  stEle.storeOrdNum_=(storeOrdNum)
                  /* if storeOrdNr not exists then generate a single unique store order number for  a combination of store hier lfd and dcNr*/
                  hmSHlfdStorOrdNr += (stEle.hier_lfd + dcEle.dcno -> storeOrdNum)

                } //end of while			
                if (rs != null) rs.close()

              } // end of stOrdNr check 

            } // end of if check 	
          }) // end of stEle
        }) // end of dcEle
      }) // end of artEle

    } catch {
      case e: Exception => {
        log.error("setStoreOrdNum() failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
      if (stOrdPstmt != null) stOrdPstmt.close()

    } //end of try 
  } // end of setStoreOrdNum

	/**
	 * To get the moq and order factor of a DC, will be used in saving a newly added article in add article functionality
	 */
	def getMOQAndFactor(artNo: Int, varNo: Int, bundleNo: Int, storeHielLfd: Int, dcSuppNo: Int, con: Connection): ListBuffer[Int] = {
		log.info("Params For MOQ And Factor artNo:" + artNo + " varNo:" + varNo + " bundleNo:" + bundleNo + " storeHielLfd" + storeHielLfd + " dcSuppNo:" + dcSuppNo)
		var liResult = new ListBuffer[Int]()
		try {
			var stmt: CallableStatement = con.prepareCall("{call zb020k01.GET_MIAB_MENGE_VIELFACH(?,?,?,?,?,?,?,?)}")

			/* set the input values */
			stmt.setInt(1, artNo)
			stmt.setInt(2, varNo)
			stmt.setInt(3, bundleNo)
			stmt.setInt(4, storeHielLfd)
			stmt.setInt(5, dcSuppNo)
      stmt.setDate(6, new java.sql.Date(new java.util.Date().getTime()))

			/* Register the output values */
			stmt.registerOutParameter(7, java.sql.Types.INTEGER)
			stmt.registerOutParameter(8, java.sql.Types.INTEGER)

			/* Execute the procedure call */
			stmt.execute();

			/* Fetch the result from the out parameters */
			var moq = stmt.getInt(7)
			var factor = stmt.getInt(8)

			liResult.append(moq)
			liResult.append(factor)
			log.info("Fetched List:" + liResult)
		} catch {
			case e: Exception => log.error("" ,e)
		}

		liResult
  } //end of getMOQAndFactor

    /**
   * To set available future order status (+ symbol) in the DC entities to indicate the user
   * by showing the Plus Sign beside the remaining quantity in DC Panel
     */
  def getAllFutureOrderStatus(prjId: Int, orderDate: java.sql.Date, dcDelDate: java.sql.Date, stDelDate: java.sql.Date, puar: Int, con: Connection) = {
    val finalnewOrdersCountQuery = newOrdersCountQuery + newOrdersCountQueryWhereClause(puar)   
    val pstmt = con.prepareStatement(finalnewOrdersCountQuery)
        var lbFutureOrds = new ListBuffer[OrdersForPlusEntity]()
        try {
                    pstmt.setInt(1, prjId)
                    pstmt.setDate(2, orderDate)
      pstmt.setDate(3, dcDelDate)
                    pstmt.setDate(4, stDelDate)
                    pstmt.setString(5, RootAppConstants.STOC_TYP)
                    pstmt.setString(6, RootAppConstants.STATUS_EXP)
                    //pstmt.setString(7, RootAppConstants.STATUS_CLO)
                    log.debug("newOrdersCountQuery:" + finalnewOrdersCountQuery)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
                       val artNr = rs.getInt("ART_NR")
                       val varNr = rs.getInt("VAR_NR")
                       val bdlNr = rs.getInt("GEBI_NR")
                       val dcNr = rs.getInt("DC_NR")
                       val orderNr = rs.getInt("ORD_NR")
        lbFutureOrds.append(OrdersForPlusEntity(ArtVarGeb(artNr, varNr, bdlNr), dcNr, orderNr))
      } //end of while 
                    if (rs != null) rs.close()
        } catch {
            case e: Exception => log.error("" ,e)
        } finally {
          //do final operations
            if (pstmt != null) pstmt.close()
        }
        lbFutureOrds.toList
    } //end of getInQueStockOrdersCount	

  /**
   * To set available future order status (+ symbol) in the DC entities to indicate the user
   * by showing the Plus Sign beside the remaining quantity in DC Panel
   */
  def setAvailableFutureOrderStatus(prjId: Int, orderDate: java.sql.Date, dcDelDate: java.sql.Date, stDelDate: java.sql.Date,
    liResult: HashMap[ArtVarGeb, StockAssignArticleEntity],
    lstFutOrders: List[OrdersForPlusEntity],  puar: Int, con: Connection): Unit = {
    val finalnewOrdersCountQuery = newOrdersCountQuery + newOrdersCountQueryWhereClause(puar)
    val pstmt = con.prepareStatement(finalnewOrdersCountQuery)
    try {
      if (bbxdLeadTime == null || bbxdLeadTime.trim().equals("")) {
        /* For each Article Entity, need to set no available future orders */
        liResult.foreach(ele => {
          /* For each DC entity*/
          ele._2.dcEntities.toList.foreach(dcEle => dcEle.canSelAddlStock_=(false))
        })
      } else {
        /*For each Article Entity*/
        liResult.foreach(ele => {
          /* For each DC entity*/
          ele._2.dcEntities.toList.foreach(dcEle => {
            /* If the future order is not available in the existing selected orders then assign the + symbol */
            val plusEntity = lstFutOrders.filter(a => a.avg == ArtVarGeb(ele._2.artNo, ele._2.varNo, ele._2.bundleNo) && a.dcSuppNo == dcEle.dcno)
            if (plusEntity.size > 0) {
              val existOrdLi = dcEle.orderList.map(_.ordNo)
              plusEntity.foreach(fuOrd => if (!existOrdLi.contains(fuOrd.orderNr)) {
                dcEle.canSelAddlStock_=(true)
              })
            } //available future orders check  				  					   
          })
        })
      } //end of BBXD Lead Time existence check.
    } catch {
      case e: Exception => log.error("" ,e)
    } finally {
      //do final operations
      if (pstmt != null) pstmt.close()
    }
  } //end of getInQueStockOrdersCount		

  /**
   * To get the available stock orders as an orders entity list for that DC and article
   */
  def getAllStockOrdersList(orderDate: java.sql.Date, prjID: Int, storeDelDate: java.sql.Date, params: StockAssignSelectedEntity, con: Connection,isAutoExchange:Boolean=false,isFromBBD:Boolean=false,artNr:String=null): ListBuffer[StockOrderEntity] = {
         log.info(s"${RootAppConstants.TRANS_BEGIN} getAllStockOrdersList STAS process started."); val startTime = getLogTime
         var OrderEntLi = new ListBuffer[StockOrderEntity]()
         val finalavlStockOrdersQuery = avlStockOrdersQuery + getClause(params.puar,isAutoExchange,artNr,isFromBBD)
        try {
            val stmt = con.prepareStatement(finalavlStockOrdersQuery.toString())

      //            /* Get the absolute value of a BBXD Lead time */
      //            var leadTime = Integer.parseInt(bbxdLeadTime)
      //            
      //            /* If (delDate - bbxd lead time correction) is Sunday and CONSIDER_SUNDAY_LEADTIME_CORR is false then the lead time has to be reduced
      //						 * to get the below date */
      //						if(isSunday(getRequiredDayDate(delDate, leadTime)) && !isSunConForLeadTimeCorr) leadTime = (leadTime + -1)

            val slHierNo = getVLHierLfd(prjID, con).get
            /* set the input values */
            stmt.setDate(1, orderDate)
            stmt.setDate(2, orderDate)
            stmt.setInt(3, prjID)
            stmt.setInt(4, slHierNo)
            stmt.setDate(5, storeDelDate)
            stmt.setString(6, RootAppConstants.STOC_TYP)
            stmt.setString(7, RootAppConstants.STATUS_EXP)
//            stmt.setString(8, RootAppConstants.STATUS_CLO)
            //stmt.setInt(4, leadTime)

            log.debug(" Query for getStockOrdersList:" + finalavlStockOrdersQuery)
      val rs = stmt.executeQuery()
            while (rs.next()) {
                val artNr = rs.getInt("artNr")
                val varNr = rs.getInt("varNr")
                val gebiNr = rs.getInt("gebiNr")
                val dcNr = rs.getInt("dcNr")
                val vlHLfd = rs.getInt("vlHLfd")
                val vorbestArtId = rs.getInt("vorbestArtId")
        val tid = rs.getInt("tid")
                val orderNo   = rs.getInt("orderNo")
                val orderDate = rs.getDate("orderDate")
                val delDate = toUtilDate(rs.getDate("delDate"))
        val supplNo = rs.getInt("supplNo")
                val ordQty  =  rs.getFloat("ordQty")
                var recQty  =  rs.getFloat("recQty")
        if (rs.wasNull()) recQty = Float.NaN
                var waMenge = rs.getFloat("wa_menge")
                //if (rs.wasNull()) ufmStock = Float.NaN
                val distQty = rs.getFloat("distQty")
                val nnbp    = rs.getFloat("nnek_eur")
                val ordArtId = rs.getInt("ordArtId")

        /* To create an existing order entity, which will be added to the DC */
				val avg =ArtVarGeb(artNr, varNr, gebiNr)
                val enty = StockOrderEntity(ArtVarGeb(artNr, varNr, gebiNr), dcNr, vlHLfd, vorbestArtId, tid, orderNo, delDate, supplNo, ordQty, recQty, distQty, nnbp, ordArtId, false)
                enty._giQty =waMenge
                if(!OrderEntLi.exists(x=>(x.avg==avg && x.ordNo==orderNo)) )OrderEntLi.append(enty)
      } //end of while
            log.debug("getStockOrdersList :" + OrderEntLi)
            if (rs != null) rs.close()
        } catch {
            case e: Exception => log.error("" ,e)
        } finally {
          log.info(s"${RootAppConstants.TRANS_END} getAllStockOrdersList STAS process ended."+ getLogDuration(startTime))
          log.debug(" Pams for getStockOrdersList:" + " prjID:" + prjID + " storeDelDate:" + storeDelDate)
          log.debug(" No of stock orders fetched from DB: " + OrderEntLi.size)
        }
        OrderEntLi
    } //end of getStockOrdersList    

  /**
   * To get the article query related to the given filter criteria.
   */
  def getArticleFilterQuery(filterParams: StockAssignSelectedEntity, saEnty: StockAssignArticleEntity = null,exartStr:String=null): String = {
    var resultQuery = ""
    if (filterParams != null) {
      if (saEnty == null) {
        resultQuery = (getArtDCStQueryHeader(filterParams) + filterParams.getParamWhereClause(exartStr) + artDCStFilterQueryTail)
      } else {
        resultQuery = (getArtDCStQueryHeaderForReresh(filterParams, saEnty) + filterParams.getParamWhereClause(exartStr) + artDCStFilterQueryTail)
      }
    }

    resultQuery
  } //end of getArticleFilterQuery

  /**
	 * To get the sales line hierarchical number by giving the project id.
	 */
	def getVLHierLfd(projectId: Int,  con: Connection): Option[Int] = {
    var slHierLfd: Option[Int] = None
		try {
			val pstmt = con.prepareStatement(slHierLfdQuery)
			/* set the input values */
			pstmt.setInt(1, projectId)
			pstmt.setInt(2, RootAppConstants.KZ_AKTIV)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        slHierLfd = Some(rs.getInt("sl_hier_lfd"))
      } //end of while	
		} catch {
			case e: Exception => log.error("Unable to fetch the sales line hierarchical number for project id:" + projectId + "  " ,e)
		} finally {
			log.debug("Fetched VL HierLfd:" + slHierLfd + " for poject id:" + projectId)
		}

		slHierLfd
  } //end of getMOQAndFactor	

	/**
   * To get the subsystem number of an article
	 */
	def getArticleSubSysNo(artNo: Int, varNo: Int, bundleNo: Int, orderDate: java.sql.Date, slHierLfd: Int, con: Connection): Option[Int] = {
		log.debug("Params For getArticleSubSysNo artNo:" + artNo + " varNo:" + varNo + " bundleNo:" + bundleNo + " slHierLfd" + slHierLfd)
    var subSysNo: Option[Int] = None
    try {
      var stmt: CallableStatement = con.prepareCall("{? = call ZB150K01.getSubsysNr(?,?,?,?,?)}")

      /* Set Result Type, by registering the out parameter */
      stmt.registerOutParameter(1, java.sql.Types.INTEGER)

			/* set the input values */
			stmt.setInt(2, artNo)
			stmt.setInt(3, varNo)
			stmt.setInt(4, bundleNo)
			stmt.setDate(5, orderDate)
      stmt.setInt(6, slHierLfd)

			/* Execute the procedure call */
			stmt.execute()

			// get result
      subSysNo = Some(stmt.getInt(1))
		} catch {
			case e: Exception => log.error(" Unable to fetch the subsystem number of an article:" + artNo + " " ,e)
		} finally {
			log.debug("Fetched SubSysNo:" + subSysNo + " for an article:" + artNo)
		}

		subSysNo
  } //end of getArticleSubSysNo	

  /* To set parameters to prepared statement of the where clause based on the selected filter values */
  def setParamToPstmt(pStmt:PreparedStatement, filterEnty: StockAssignSelectedEntity) {
    var index = 1
    pStmt.setString(index, filterEnty.distType)
    index = index + 1
    pStmt.setDate(index, DateUtil.toSqlDate(filterEnty.orderDay))
    index = index + 1
    pStmt.setLong(index, filterEnty.projektID)
    index = index + 1
    if (filterEnty.selDC != null && filterEnty.selDC.nonEmpty) {
      pStmt.setInt(index, filterEnty.selDC.toInt)
      index = index + 1
    }
    if (filterEnty.deliveryDaySID != null && !filterEnty.deliveryDaySID.trim().equals("")) {
      pStmt.setDate(index, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
      index = index + 1
    }
    if (filterEnty.cutOffTime != null && !filterEnty.cutOffTime.trim().equals("")) {
      if (filterEnty.cutOffTime.trim().equals("1+2")) {
        pStmt.setInt(index, 1)
        index = index + 1
        pStmt.setInt(index, 2)
        index = index + 1
      } else {
        pStmt.setInt(index, filterEnty.cutOffTime.toInt)
        index = index + 1
      }
    }
    
  }//end of setParamtoPstmt    
  
  
   def getClause(puar: Int,isAutoExchange:Boolean=false,artNr:String=null,isFromBBD:Boolean=false): StringBuffer = {
    var queryString = new StringBuffer()
    (RootApp.considerOnlyGRE(puar)) match {
      case true  => queryString.append("and zlb.artikel_status ='GRE'")
      case false => queryString.append("and (zlb.artikel_status is null or NVL (zlb.artikel_status, 'NEW') IN ( 'EXP','GRE','WWS','QU_UPD','PR_UPD') )")
      //and (zlb.artikel_status is null or NVL (zlb.artikel_status, 'NEW') IN ( 'EXP','GRE') ) 
    }
    if(isAutoExchange)queryString.append(" and zlb.art_nr in("+artNr+")")
    queryString
  }


  /**
   * To get the header query based on the given filter criteria
   */
  def getArtDCStQueryHeader(filterParams: StockAssignSelectedEntity): String = {
	val result = """
	select zb_pred.bestell_dat,
zb_pred.liefer_dat,
zbv.art_nr,
zbv.var as var_nr,
zbv.gebi_nr,
zbv.subsys_art_nr,
nvl(zbv.soll_menge_1, 0) soll_menge_1,
nvl(zbv.soll_menge_2, 0) soll_menge_2,
nvl(zbv.soll_menge_3, 0) soll_menge_3,
nvl(zbv.soll_menge_4, 0) soll_menge_4,
nvl(zbv.akt_menge_1, 0) akt_menge_1,
nvl(zbv.akt_menge_2, 0) akt_menge_2,
nvl(zbv.akt_menge_3, 0) akt_menge_3,
nvl(zbv.akt_menge_4, 0) akt_menge_4,
nvl(zbv.miab_menge, 1) miab_menge,
nvl(zbv.vielfach_kz, 0) vielfach_kz,
zb_pred.lager_lief_nr,
--zb_stock.lief_nr,
--zb_stock.bestell_nr,
zb_pred.hier_lfd,
zbv.verteil_kz,
zbv.tid,
zbv.tid_lief,
zpax.projektartikel_xd_id projArtId,
zbv.vorbest_art_xd_id,
zbv.BESTELLUNG_ZUGEORDNET verteilt,
zbv.markt_bestell_art_xd_id stOrdArtId
--zlb.ek_preis_eur
,zbv.markt_bestell_nr_1 as storeOrdNum --1EGT97604- Implementation of an article exchange functionality
,zpax.IBC_KZ as IBC_KZ
from zb_projektartikel_xd zpax,
zb_bestellung zb_pred, --PRED
--zb_bestellung zb_stock, --STOCK
zb_bkz_verteilung zbv,
zb_sortgroup_cfa cfa
--zb_lief_bestellung zlb
where 1=1
and zpax.art_nr = zbv.art_nr
and zpax.projektartikel_xd_id=zbv.projektartikel_xd_id
and zpax.projektartikel_xd_id=cfa.projektartikel_xd_id
and zpax.var = zbv.var
and zpax.gebi_nr = zbv.gebi_nr
--and zlb.art_nr = zbv.art_nr
-- and zlb.var = zbv.var
-- and zlb.gebi_nr = zbv.gebi_nr
and zb_pred.tid = zbv.tid(+)
--and zlb.tid = zbv.tid_lief
--and zb_stock.tid(+) = zbv.tid_lief
"""

		result
  } //end of getArtDCStQuery

  /**
   * To get the header query based on the given filter criteria
   */
  def getArtDCStQueryHeaderTemp(filterParams: StockAssignSelectedEntity): String = {
			val result = """
select zb_pred.bestell_dat, 
       zb_pred.liefer_dat, 
       zbv.art_nr,  
       zbv.var as var_nr, 
       zbv.gebi_nr, 
       zbv.subsys_art_nr,
       nvl(zbv.soll_menge_1, 0) soll_menge_1,
       nvl(zbv.soll_menge_2, 0) soll_menge_2, 
       nvl(zbv.soll_menge_3, 0) soll_menge_3, 
       nvl(zbv.soll_menge_4, 0) soll_menge_4,
       nvl(zbv.akt_menge_1, 0) akt_menge_1, 
       nvl(zbv.akt_menge_2, 0) akt_menge_2, 
       nvl(zbv.akt_menge_3, 0) akt_menge_3, 
       nvl(zbv.akt_menge_4, 0) akt_menge_4,     
       nvl(zbv.miab_menge, 1) miab_menge, 
       nvl(zbv.vielfach_kz, 0) vielfach_kz,
       zb_pred.lager_lief_nr, 
       zb_stock.lief_nr,
       zb_stock.bestell_nr,
       zb_pred.hier_lfd,
       zbv.verteil_kz,
       zbv.tid,
       zbv.tid_lief,
       zlb.ek_preis_eur
   from zb_projektartikel_xd zpax, 
        zb_bestellung zb_pred,  --PRED
        zb_bestellung zb_stock, --STOCK
        zb_bkz_verteilung zbv,
        zb_lief_bestellung  zlb        
where zpax.art_nr = zbv.art_nr
   and zpax.var = zbv.var
   and zpax.gebi_nr = zbv.gebi_nr       
   and zlb.art_nr(+) = zbv.art_nr
   and zlb.var(+) = zbv.var
   and zlb.gebi_nr(+) = zbv.gebi_nr
   and zb_pred.tid = zbv.tid
   and zlb.tid(+) = zbv.tid_lief
   and zb_stock.tid(+) = zbv.tid_lief
   and zb_pred.bestell_typ = 'STAS'   
"""

		result
  } //end of getArtDCStQuery

	val artDCStFilterQueryTail = " order by zbv.art_nr, zbv.var, zbv.gebi_nr, zb_pred.hier_lfd "

	/**
	 * To get the header query for the article which is sent as a param,
	 * Generally this will be used when we refresh the particular article.
	 *
	 * Note:- To refresh a particular article
   */
  def getArtDCStQueryHeaderForReresh(filterParams: StockAssignSelectedEntity = null, saEnty: StockAssignArticleEntity): String = {
    val result = getArtDCStQueryHeader(filterParams) +
		" and zbv.art_nr = " + saEnty.artNo + " and zbv.var = " + saEnty.varNo + " and zbv.gebi_nr = " + saEnty.bundleNo + " "

    result
  } //end of getArtDCStQueryHeaderForReresh

  /*val newArtDcStQuery = """
SELECT art.ART_NR art_nr, art.VAR var_nr, art.EK_GEBI_NR ek_gb_nr, 
 			art.LIEF_NR dc_nr, art.HIER_LFD st_nr
			FROM ZB_MA_NWW_AUFL_DAT art, zb_projektartikel_xd zpx , zb_projekte_xd zpax
			WHERE GUELTIG_KZ = 1
				AND AKTIV_STATUS = 0
				AND SPERR_STAT  <= 2 
				AND trunc(sysdate) BETWEEN art.gueltig_ab and art.gueltig_bis
				AND art.art_nr    = zpx.art_nr
				AND art.EK_GEBI_NR     = zpx.gebi_nr
				AND art.var         = zpx.var
				AND zpx.projekt_xd_id = zpax.projekt_xd_id
				AND zpax.status        = 'IWO'
				AND art.ART_NR = ?
				AND art.VAR = ?
				AND art.EK_GEBI_NR = ?   
				AND zpx.projekt_xd_id = ? 
				ORDER BY art.ART_NR, art.VAR, art.EK_GEBI_NR, art.LIEF_NR, art.HIER_LFD
"""	*/

  val avlStockOrdersQuery = """
SELECT DISTINCT zlb.art_nr artNr, 
       zlb.var varNr,
       zlb.gebi_nr gebiNr,
       zb.lager_lief_nr dcNr,
       zkd.hier_lfd vlHLfd,
       zlb.vorbest_art_xd_id vorbestArtId,
       zlb.tid              tid, 
       zlb.bestell_nr       orderNo, 
       zb.bestell_dat       orderDate, 
       zb.liefer_dat        delDate,
       zb.lief_nr           supplNo, 
       zlb.bestell_menge    ordQty,
       zlb.liefer_menge     recQty,
       --zbv.wa_menge         ufmstock,
       (SELECT SUM (wa_menge)
  FROM zb_bkz_verteilung
  WHERE tid_lief = zb.tid
  AND art_nr     = zlb.art_nr
  AND var        = zlb.var
  AND gebi_nr    = zlb.gebi_nr
  ) as "wa_menge" ,
       zlb.verteilte_menge  distQty,
       zkd.nnek_eur         nnek_eur,
       zlb.VORBEST_ART_XD_ID ordArtId
  FROM zb_bestellung            zb,
       zb_lief_bestellung       zlb,       
       zb_projektartikel_xd     zpax,
       zb_projekt_art_vl_xd     zpavx,
       ZB_MA_NWW_HIER_KALK_DAT  zkd
       --zb_bkz_verteilung        zbv
  WHERE zlb.projektartikel_xd_id = zpax.projektartikel_xd_id
  and zpax.projektartikel_xd_id=zpavx.projektartikel_xd_id
  and zb.projekt_vl_xd_id=zpavx.projekt_vl_xd_id
  and trunc(?) between zpax.gueltig_ab and zpax.gueltig_bis
  and trunc(?) between zpavx.gueltig_ab and zpavx.gueltig_bis
  and zpax.projekt_xd_id = ?
  and zpax.art_nr = zlb.art_NR
  and zpax.var = zlb.var
  and zpax.gebi_nr = zlb.gebi_nr  
  and zkd.art_nr        =  zlb.art_NR
  and zkd.var           =  zlb.var
  and zkd.hier_lfd      =  ?  -- VL Hier Lfd
  and zkd.ek_gebi_nr    =  zlb.gebi_nr
  and zkd.lief_nr       =  zb.lager_lief_nr
  and zb.liefer_dat between zkd.gueltig_ab and zkd.gueltig_bis
  	--Store Del Date
  and zb.LIEFER_DAT <= trunc(?)
  and zb.tid            = zlb.tid
  and zb.BESTELL_TYP    = ?
  and zb.BESTELL_STATUS = ?
 --and zb.tid=zbv.tid_lief(+)
 -- and (zlb.artikel_status is null or NVL (zlb.artikel_status, 'NEW') IN ( 'EXP','GRE') ) 
  --and zlb.bestell_menge > 0 
"""

  val  avlStockOrders4artQuery = """
SELECT DISTINCT zlb.art_nr artNr, 
       zlb.var varNr,
       zlb.gebi_nr gebiNr,
       zb.lager_lief_nr dcNr,
       zkd.hier_lfd vlHLfd,
       zlb.vorbest_art_xd_id vorbestArtId,
       zlb.tid              tid, 
       zlb.bestell_nr       orderNo, 
       zb.bestell_dat       orderDate, 
       zb.liefer_dat        delDate,
       zb.lief_nr           supplNo, 
       zlb.bestell_menge    ordQty,
       zlb.liefer_menge     recQty,
      -- zbv.wa_menge         ufmstock,
       (SELECT SUM (wa_menge)
  FROM zb_bkz_verteilung
  WHERE tid_lief = zb.tid
  AND art_nr     = zlb.art_nr
  AND var        = zlb.var
  AND gebi_nr    = zlb.gebi_nr
  ) as "wa_menge" ,
       zlb.verteilte_menge  distQty,
       zkd.nnek_eur         nnek_eur,
       zlb.VORBEST_ART_XD_ID ordArtId
  FROM zb_bestellung            zb,
       zb_lief_bestellung       zlb,       
       zb_projektartikel_xd     zpax,
   	   zb_projekt_art_vl_xd     zpavx,
       ZB_MA_NWW_HIER_KALK_DAT  zkd,
       zb_bkz_verteilung        zbv
       
  WHERE zlb.projektartikel_xd_id = zpax.projektartikel_xd_id
  and zpax.projektartikel_xd_id=zpavx.projektartikel_xd_id
  and zb.projekt_vl_xd_id=zpavx.projekt_vl_xd_id
  and trunc(?) between zpax.gueltig_ab and zpax.gueltig_bis
  and trunc(?) between zpavx.gueltig_ab and zpavx.gueltig_bis
  and zpax.projekt_xd_id = ?
  and zpax.art_nr = zlb.art_NR
  and zpax.var = zlb.var
  and zpax.gebi_nr = zlb.gebi_nr  
  and zkd.art_nr        =  zlb.art_NR
  and zkd.var           =  zlb.var
  and zkd.hier_lfd      =  ?  -- VL Hier Lfd
  and zkd.ek_gebi_nr    =  zlb.gebi_nr
  and zkd.lief_nr       =  zb.lager_lief_nr
  and zb.liefer_dat between zkd.gueltig_ab and zkd.gueltig_bis
  	--Store Del Date
  and zb.LIEFER_DAT <= trunc(?)
  and zb.tid            = zlb.tid
  and zb.BESTELL_TYP    = ?
  and zb.BESTELL_STATUS = ?
  and zb.tid=zbv.tid_lief
  
 -- and (zlb.artikel_status is null or NVL (zlb.artikel_status, 'NEW') IN ( 'EXP','GRE') ) 
  and zlb.art_NR     = ?
  and zlb.var        = ?
  and zlb.gebi_nr    = ?
"""
  
  val slHierLfdQuery = """
 select zv.hier_lfd sl_hier_lfd
 from zb_vl zv
      ,ZB_PROJEKTE_VL_XD zpvx
  where  1=1
  and sub_in_hier_lfd is null 
  and zv.vl_id        = zpvx.vl_id
  and zpvx.projekt_xd_id = ?
  and kz_aktiv           = ?
"""

  /* To get the count of available new orders, which are later than the given order date */
  val newOrdersCountQuery = """
 SELECT zlb.art_nr ART_NR, 
       zlb.var VAR_NR,
       zlb.gebi_nr GEBI_NR,
       zb.lager_lief_nr DC_NR,
       zlb.BESTELL_NR ORD_NR from zb_lief_bestellung zlb,zb_bestellung zb, zb_projektartikel_xd zpax
	where zlb.projektartikel_xd_id = zpax.projektartikel_xd_id
    and zpax.projekt_xd_id = ?
    and trunc(?) between zpax.gueltig_ab and zpax.gueltig_bis
		-- (dcDelDate + 1) and stDelDate
    and zb.LIEFER_DAT between trunc(? + 1) and trunc(?) 
	and zb.tid = zlb.tid
  	and zb.BESTELL_TYP = ?
	and zb.BESTELL_STATUS = ?
	--and (zlb.artikel_status is null or zlb.artikel_status != ?)  
"""

  def  newOrdersCountQueryWhereClause(puar: Int) = if(RootApp.considerOnlyGRE(puar)) "and zlb.artikel_status='GRE'" else "and (zlb.artikel_status is null or zlb.artikel_status != 'CLO')"
  /**
   * To get the list of StockAssign Article Entity(Including dc and store) based on the newly selected articles
   */
  def getExchangeArtDcStList(newArtParam: List[StockAssignExchangeArtEntity], filter: StockAssignSelectedEntity,isAutoExchange:Boolean=false,isFromBBD:Boolean =false): HashMap[ArtVarGeb, StockAssignArticleEntity] = {
    val con = RootApp.datasource.getConnection()

    var liResult = new HashMap[ArtVarGeb, StockAssignArticleEntity]
    try {
      /* Null and existence check */
      (newArtParam == null || newArtParam.size == 0) match {
        case true => /* Do nothing */
        case false => {
          /* Get the art, dc, st info from in memory data */
          /* Article DC St master  data Refresh is skipping after De performance issue in STAS*/
          var artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filter.orderDay,null,false)

          val filterCriteria = (ele: ArtDCStoreTreeEntity) => {
            (filter.selDC != null && filter.selDC.nonEmpty) match {
              case true => {
                (ele.projStatus.equalsIgnoreCase("IWO") && ele.projId == filter.projektID && ele.bkCode <= 2 &&
                  (filter.orderDay.compareTo(ele.fromDt) >= 0 && filter.orderDay.compareTo(ele.toDt) <= 0) && (ele.dcId == filter.selDC.toInt))
              }
              case false => {
                (ele.projStatus.equalsIgnoreCase("IWO") && ele.projId == filter.projektID && ele.bkCode <= 2 &&
                  (filter.orderDay.compareTo(ele.fromDt) >= 0 && filter.orderDay.compareTo(ele.toDt) <= 0))
              }
            }
          }

          var mdResult = artDcStInfoMap.filter(ele => filterCriteria(ele))
          val artStr = newArtParam.map(_.art_no).mkString(",")
          /* Get the list of total orders available */
          var allOrdLi = getAllStockOrdersList(toSqlDate(filter.orderDay), filter.projektID, toSqlDate(filter.deliveryDaySID),  filter, con,isAutoExchange,isFromBBD,artStr)

          /* Show all orders which are  having remaining stock > 0 */
          var totalOrdLi = allOrdLi.filter(_.remStock() > 0)

          /** Loop through each new art param */
          newArtParam.foreach(newParam => {
            var artID = ArtVarGeb(newParam.art_no, newParam.varnr, newParam.gebi_nr)
            var li = mdResult.filter(artDcStTreeTnty => { artDcStTreeTnty.avg.equals(artID) })
            if (li.size > 0) {
              var newArtDcSt = getArtDcStEntity(li, con, filter, totalOrdLi).values.toList
              if (newArtDcSt != null && newArtDcSt.size > 0) liResult += (artID -> newArtDcSt(0))
            } else {
              log.info("For article:" + artID + " there is no data ")
            }
          })

          /* The following operations are handled here 
			 * 1. Set the distributed orders list even though they are not selected, to know whether the distribution exists in DB for given order 
			 * 2. Filter the DC order list, only selected orders will be the part of dc entity orderList attribute */
          liResult.values.foreach(artEnty => {
            artEnty.dcEntities.foreach(dcEnty => {
              dcEnty.distOrderNos_=(dcEnty.ordStMap.keys.toList)
              dcEnty.orderList.foreach(ordEnt => {
                if (ordEnt.delDate.compareTo(filter.delDayDc.get) <= 0) ordEnt.isSelected_=(true)
              })
            })
          })

          /**
           * To check the status of the stock orders availability
           * and update the dc entities
           */
          val lstFutOrders = getAllFutureOrderStatus(filter.projektID, toSqlDate(filter.orderDay), toSqlDate(filter.delDayDc.get), toSqlDate(filter.deliveryDaySID), filter.puar, con)
          setAvailableFutureOrderStatus(filter.projektID, toSqlDate(filter.orderDay), toSqlDate(filter.delDayDc.get), toSqlDate(filter.deliveryDaySID), liResult, lstFutOrders, filter.puar, con)
        }
      }

    } catch {
      case sqlE: SQLException => {
        log.error("getNewArtDcStList is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getNewArtDcStList is failed:" ,e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try

    liResult
  } //end of getExchangeArtDcStList  
  /** Operation to Update IBC Details Information in save process  */

  def updateIBC(stasArtEnty: ListBuffer[StockAssignArticleEntity], filter: String): Int = {
    var result = 0
    val con = RootApp.datasource.getConnection()
    val pstmt: PreparedStatement = con.prepareStatement(update_IBC_KZ_Query)
    try {
      stasArtEnty.foreach(stasEle => {
        pstmt.setInt(1, if (stasEle.getIBCheck) 1 else 0) 
        pstmt.setString(2, UFMUtils.trim(filter, 12))
        /** where Clause  */
        pstmt.setInt(3, stasEle.projArtId)
        pstmt.addBatch()
      })
      val updateCounts = pstmt.executeBatch()
      try {
        val totalUpdated = updateCounts.foldLeft(0)((acc, c) => acc + (if (c > 0) c else 0))
        log.info("updateBBDDistQty batch update counts: " + updateCounts.mkString(",") + " totalUpdated:" + totalUpdated)
        result = totalUpdated
      } catch {
        case e: Throwable => log.warn("Could not compute update counts", e)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("updateIBC operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateIBC operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of finally
    result
  } //end of updateOrderQty
  
  /** Operation to Update IBC Details Information in save process  */

  def updateBBDDistQty(stasArtEnty: ListBuffer[StockAssignExchangeArtEntity], USER: String): Int = {
    var result = 0
    val con = RootApp.datasource.getConnection()
    val pstmt: PreparedStatement = con.prepareStatement(update_BBD_DIST_QTY_Query)
    log.info("updateBBDDistQty bbd articles bbd qty update " + stasArtEnty.size)
    try {
      stasArtEnty.foreach(stasEle => {
        log.info("AutoArticleExchange updateBBDDistQty artNr : "+stasEle.art_no+" varNr :"+stasEle.varnr+" gebiNr :"+stasEle.gebi_nr+" dcNr : "+stasEle.dcEntity.dcNr +" DIST_QTY_BOX : "+stasEle.dist_Qty+" bbdDate : "+stasEle.bbdDate)
        pstmt.setFloat(1, stasEle.dist_Qty) 
        pstmt.setString(2,USER)
        
        /** where Clause  */
        pstmt.setInt(3, stasEle.art_no)
        pstmt.setInt(4, stasEle.varnr)
        pstmt.setInt(5, stasEle.gebi_nr)
        pstmt.setInt(6, stasEle.dcEntity.dcNr)
        pstmt.setDate(7, DateUtil.toSqlDate(stasEle.bbdDate))
        pstmt.addBatch()
      })
      pstmt.executeBatch()
    } catch {
      case sqlE: SQLException => {
        log.error("updateBBDDistQty operation is failed for BBD articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateBBDDistQty operation is failed for BBD articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of finally
    result
  } //end of updateOrderQty
  

  /*Query to get store order number */
  val storeOrdNumberQuery  = """  
								      zb020k01.get_new_ordernumber(    
								                                        ?   --pi_bestell_dat
								                                       ,?   --pi_hier_lfd_vl
								                                       ,?   --pi_hier_lfd_markt
								                                       ,?   --l_projart.eksg
								                                       ,?   --pi_liefer_dat
								                                       ,-1
								                                       ,1
								                                       ,'STAS'
								                                       ,?   --l_lager_lief_nr
								                                       )     as storeOrdNum 
								                                       
	 
"""

  val cutOffTimeWithOutStoreExceQuery = """
    
						    select 
						         best_ende_zeit1 as cutOffTime1
						        ,best_ende_zeit2 as cutOffTime2
						        
						 from 
						ZB_EKSG_BEST_ENDE_XD a
						,ZB_EKSG_XD b
						
						where 1=1 
						and a.eksg_xd_id =b.eksg_xd_id
                        and a.hier_lfd_markt is null
						and b.eksg = ?
						
    
    """    
   val update_IBC_KZ_Query = """
    UPDATE zb_projektartikel_xd SET
          ibc_kz = ?,
          aend_pers_nr =?,
       --   letz_aend_dat =sysdate, performance issue resolve
          LETZ_AEND_DAT_IBC =sysdate
          WHERE projektartikel_xd_id =?
    """
   
   val update_BBD_DIST_QTY_Query ="""
     UPDATE ZB_BBD_AUTOAVG_EXCHANGE SET
          DIST_QTY_BOX = ?,
          aend_pers_nr =?,
         LETZ_AEND_DAT= sysdate WHERE art_nr =? and var =? and gebi_nr =? and  dcnr =?  and trunc(BBD_DATE) = trunc(?)"""
}//end of class