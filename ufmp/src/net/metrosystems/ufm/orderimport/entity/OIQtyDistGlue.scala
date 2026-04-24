package net.metrosystems.ufm.orderimport.entity

import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import scala.annotation.serializable
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.DateUtil.toUtilDate
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.stockassignment.entity.SplitEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignArtDcStEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignArticleEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignDCEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignSelectedEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignStoreEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignStoreGlue
import net.metrosystems.ufm.stockassignment.entity.StockAssignmentArticleGlue
import net.metrosystems.ufm.stockassignment.entity.StockOrderEntity
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.stockassignment.entity.StockOrderEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.text.SimpleDateFormat
import java.util.Date
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import net.metrosystems.ufm.ordermaintenance.entity.OMUtilGlue
import net.metrosystems.ufm.ordermaintenance.xdock.entity._
import net.metrosystems.ufm.supplierassignment.entity._
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.web.RootAppConstants._
import java.sql.Statement
import java.math.BigInteger
import scala.math.{ abs, pow, round }
import net.metrosystems.ufm.orderimport.OIErrors
import net.metrosystems.ufm.common.util.UFMUtils

@serializable
case class OIQtyDistGlue() extends DBGlue[StockAssignArtDcStEntity] {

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

  def stocOrdMapping = (rs: ResultSet) => {
    val artNr = rs.getInt("artNr")
    val varNr = rs.getInt("varNr")
    val gebiNr = rs.getInt("gebiNr")
    val dcNr = rs.getInt("dcNr")
    //val vlHLfd = rs.getInt("vlHLfd")
    val vorbestArtId = rs.getInt("vorbestArtId")
    val tid = rs.getInt("tid")
    val orderNo = rs.getInt("orderNo")
    val orderDate = toUtilDate(rs.getDate("orderDate"))
    val delDate = toUtilDate(rs.getDate("delDate"))
    val supplNo = rs.getInt("supplNo")
    val ordQty = rs.getFloat("ordQty")
    var recQty = rs.getFloat("recQty")
    if (rs.wasNull()) recQty = Float.NaN
    val distQty = rs.getFloat("distQty")
    //val nnbp    = rs.getFloat("nnek_eur")
    val ordArtId = rs.getInt("ordArtId")

    /* To create an existing order entity, which will be added to the DC */
    val stOrdEnty = StockOrderEntity(ArtVarGeb(artNr, varNr, gebiNr), dcNr, -1, vorbestArtId, tid, orderNo, delDate, supplNo, ordQty, recQty, distQty, -1f, ordArtId, false)
    stOrdEnty.ordDate_=(orderDate)
    stOrdEnty
  }
  
 
  def omXDMapping = (rs: ResultSet) => {
    new OMXDFlatEntity(
      rs.getInt("artNo"), rs.getInt("varNo"), rs.getInt("gebiNo"), rs.getInt("subSysNo"), 
      rs.getFloat("dcMoq"),rs.getBoolean("dcOrdFactor")
      ,rs.getInt("dcNo") , rs.getFloat("ufmPrice"), rs.getInt("ordNo")
      , rs.getString("ordStatus"),rs.getString("distOrdStatus"),rs.getString("distUpdStatus")
      , rs.getDate("stocOrdDay"),  rs.getDate("stocDelDay") 
      , rs.getDate("distDelDay"),  rs.getDate("distOrdDay"),  rs.getInt("suppNo"),rs.getString("suppName")
      , rs.getFloat("akt_menge_1"), rs.getFloat("akt_menge_2"), rs.getFloat("akt_menge_3"), rs.getFloat("akt_menge_4")
      , rs.getInt("projArtId"),  rs.getLong("salesOrdNr1"),rs.getFloat("orgAssQty"), rs.getInt("expNr"),rs.getString("ordType")  , rs.getInt("stHiefLfd"), rs.getLong("tid"), rs.getLong("tid_lief") , rs.getLong("projId") ,rs.getDate("oldStocDelDay") )
      
  } // end of  defaultMapping() 

  /*
   zlb.art_nr artNr, 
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
       zlb.verteilte_menge  distQty,
       zkd.nnek_eur         nnek_eur,
       zlb.VORBEST_ART_XD_ID ordArtId 
   */

  val dcMD = RootApp.proxyMD.getDCInfoMap()
  val bbxdLeadTime = RootApp.bbxdLeadTime
  val isSunConForLeadTimeCorr = RootApp.isSunLeadTimeCorr
val BATCH_SIZE = 50
  /* To do the chaild/dc operations */
  val artGlue = new StockAssignmentArticleGlue()
  val stGlue = new StockAssignStoreGlue()
  // var stGlue = new StockAssignStoreGlue()
  def df = new SimpleDateFormat("dd.MM.yyyy")
  //Get the current date
  val today = df.parse(df.format(new Date()))
  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

  def save(entity: StockAssignArtDcStEntity) = {}
  def update(entity: StockAssignArtDcStEntity) = {}
  lazy val paxdSupList=getPaxdSupList()
  def getPaxdSupList():ListBuffer[Long]={
    var con:Connection = null
    var paxdSupList1 = ListBuffer[Long]()
    try{
      
     con = RootApp.datasource.getConnection()
    var utilGlueSA: Option[SAUtilGlue] = None
      utilGlueSA = Some(new SAUtilGlue(con))
    paxdSupList1=utilGlueSA.get.getPaxdSupplierList()
    }
    catch {
      case sqlE: SQLException => {
        log.error("Database error, Unable to get the data" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Unable to get the data " , e)
        throw e
      }
    } 
    finally
    {
      con.close()
    }
    paxdSupList1
  }

  
  /**
   * To get the list of StockAssignDCEntity (Including dc and store) based on the given filter criteria
   */
  def getArticle(distFilter: StockAssignSelectedEntity, oige: (OIGroupEntity, ListBuffer[OIEntity]), con: Connection): HashMap[ArtVarGeb, StockAssignArticleEntity] = {
    var liResult = new HashMap[ArtVarGeb, StockAssignArticleEntity]
    try {
      if (distFilter != null) liResult

      // To log the missing Article/DC/Store information from in-memory
      val missingArticles = ListBuffer[String]()
      val missingDCs = ListBuffer[Int]()
      val missingStores = ListBuffer[Int]()
      /* Prepare the query by taking the selected input and given art enty if any */
      val artDcStQuery = getArticleFilterQuery(distFilter, oige)
      var totalOrdLi: ListBuffer[StockOrderEntity] = new ListBuffer[StockOrderEntity]()
      var artAllOrderList = {
        if (distFilter != null) {
          totalOrdLi = getStockOrders(oige._1, false, con) //.filter(_.remStock() > 0)
        }
        totalOrdLi.groupBy(_.avg)
      }

      log.debug("Query for Article DC and Store Info:" + artDcStQuery)

      (artDcStQuery == null || artDcStQuery.trim().equals("")) match {
        case true => /* Do nothig */
        case false => {
          val stmnt = con.prepareStatement(artDcStQuery)
          
          /* To set parameters to prepared statement of the where clause based on the selected filter values */
          setParamToPstmt(stmnt,distFilter)
          
          val rs = stmnt.executeQuery()
          var dcLi = new ListBuffer[Int]()
          var stLi = new ListBuffer[Int]()

          val articleMD = RootApp.proxyMD.getArticleInfoMap(distFilter.orderDay)
          val storeMD = RootApp.proxyMD.getStoreInfoMap(distFilter.orderDay)
          while (rs.next()) {
            var projArtId = rs.getInt("projArtId")
            var artNo = rs.getInt("art_nr")
            var varNo = rs.getInt("var_nr")
            var bundleNo = rs.getInt("gebi_nr")
            var subSysNo = rs.getInt("subsys_art_nr")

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
            var storeStock = 0f // value will be set at display time for each art-DC StorePanel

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
                artEnty.dcEntities.append(StockAssignDCEntity(dcSuppNo, dcMDEnty.dcName, moq, orderFactor, 0, 0, 0, 0, "1", orderList = artOrdLi))
              }

              if (!stLi.contains(storeHielLfd)) {
                /* create the st entity here */
                stLi.append(storeHielLfd)
                val newSt = StockAssignStoreEntity(dcSuppNo, stMDEnty.stNr, store_fixed, stMDEnty.stName, wishQty1, wishQty2, wishQty3, wishQty4,
                  assQty1, assQty2, assQty3, assQty4, ((assQty1 + assQty2 + assQty3 + assQty4) - (wishQty1 + wishQty2 + wishQty3 + wishQty4)), stMDEnty.stHierLfd, tid, tid_lief, stOrdArtId, storeStock)
                newSt.storeOrdNum_=(storeOrdNum) //1EGT97604- Implementation of an article exchange functionality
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
                artMDEnty.articleDescription,artMDEnty.sortText, if(artGlue.getsortFullText(artNo,varNo,distFilter)!=null) artGlue.getsortFullText(artNo,varNo,distFilter) else "", artMDEnty.sizeText, artMDEnty.cntBundle, 0, 0, 0, 0f, 12f, tid)

              /* Create the new dc for new article */
              dcLi.append(dcSuppNo)

              /* Get the available orders for current DC */
              val artOrd = artAllOrderList.get(artID).getOrElse(new ListBuffer())
              var artOrdLi = artOrd.filter(_.dcNr == dcSuppNo)
              //					val ordLi = getStockOrdersList(params.projektID, dcSuppNo, params.deliveryDaySID, artNo, varNo, bundleNo, con)											
              var newDcEnty = StockAssignDCEntity(dcSuppNo, dcMDEnty.dcName, moq, orderFactor, 0, 0, 0, 0, "1", orderList = artOrdLi)
              newArtEnty.dcEntities.append(newDcEnty)

              /* Create the new store for new article */
              stLi.append(storeHielLfd)
              val newSt = new StockAssignStoreEntity(dcSuppNo, stMDEnty.stNr, store_fixed, stMDEnty.stName, wishQty1, wishQty2, wishQty3, wishQty4,
                assQty1, assQty2, assQty3, assQty4, ((assQty1 + assQty2 + assQty3 + assQty4) - (wishQty1 + wishQty2 + wishQty3 + wishQty4)), stMDEnty.stHierLfd, tid, tid_lief, stOrdArtId, storeStock)

              newSt.storeOrdNum_=(storeOrdNum) //1EGT97604- Implementation of an article exchange functionality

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

          if (rs != null) rs.close()

          /* The following operations are handled here 
			 * 1. Set the distributed orders list even though they are not selected, to know whether the distribution exists in DB for given order 
			 * 2. Filter the DC order list, only selected orders will be the part of dc entity orderList attribute */
          liResult.values.foreach(artEnty => {
            artEnty.dcEntities.foreach(dcEnty => {
              dcEnty.distOrderNos_=(dcEnty.ordStMap.keys.toList)

            val supplierQty =   dcEnty.ordStMap.contains(-1) match {
                case true => {dcEnty.ordStMap.get(-1).get.foldLeft(0f)(_+_.dist1)}
                case false => {0f}
              }
              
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
              if(distFilter.distType ==RootAppConstants.BBST_TYP && dcEnty.distOrderNos.contains(-1))dcEnty.orderList.+=(StockOrderEntity(artEnty.avg,dcEnty.dcno,-1,0,0,-1,today,-1,supplierQty,supplierQty,supplierQty,-1,0,true))
              if (orgNoOfOrders > selOrds.size) dcEnty.canSelAddlStock_=(true)
            })
          })

          /* For newly created orders */ 
          (liResult.get(oige._1.avg).isDefined) match { 
            case true => {
              val article = liResult.get(oige._1.avg).get
              article.dcEntities.foreach(dc => {
                val artDcOrdLi:ListBuffer[StockOrderEntity] = ListBuffer()
                  
                if(oige._1.isSTAS) artDcOrdLi.appendAll(totalOrdLi.filter(_.dcNr == dc.dcno).filter(ele => DateUtil.isSameDay(ele.ordDate, today)))
                else artDcOrdLi.appendAll(totalOrdLi.filter(_.dcNr == dc.dcno)) 
                  
                artDcOrdLi.foreach(ord => {
                  (isOrderExists(dc.orderList, ord.ordNo)) match {                    
                    case false => {
                      /* Get the new split entities, either from MD or for existing store of that DC */
                      ord.setChangeType(StateChangeType.ADD)
			          dc.ordStMap.+=(ord.ordNo -> getSplitEntitesForNewOrder(dc, ord))
			          ord.isSelected_=(true)
			          dc.orderList.append(ord)
			          dc.isCalcRequired_=(true)
                    }
                    
                    case true => /* Order is already exists, nothing to do */
                  }
                })
              })
              
              article.evaluateCalcFields
              article.setChangeType(StateChangeType.UPDATE)
              
            }//end of case true
            case false => log.error("Unable to sync with newly created orders:" + oige._1.avg)
          }//end of newly created orders logic. 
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
      /* Do finally operations */
    } //end of try
    liResult
  } //end of getArtDcStList
   
  def getArticles4OMQtyDist(distFilter: StockAssignSelectedEntity, oige: OIGroupEntity, oielb: ListBuffer[OIEntity], ords4NewToOld:Boolean, con: Connection): HashMap[ArtVarGeb, StockAssignArticleEntity] = {

    var totalOrdLi: ListBuffer[StockOrderEntity] = new ListBuffer[StockOrderEntity]()

    var artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(DateUtil.getDate(distFilter.deliveryDaySID))

    val liResult = new HashMap[ArtVarGeb, StockAssignArticleEntity]
    totalOrdLi = getStockOrders(oige, ords4NewToOld, con).filter(_.remStock() > 0)
    try{
      
    val filterCriteria = (ele: ArtDCStoreTreeEntity) => {
      (distFilter.selDC != null && distFilter.selDC.nonEmpty) match {
        case true => {
          (ele.projStatus.equalsIgnoreCase("IWO") && ele.projId == distFilter.projektID && ele.bkCode <= 2 &&
            (distFilter.orderDay.compareTo(ele.fromDt) >= 0 && distFilter.orderDay.compareTo(ele.toDt) <= 0) && (ele.dcId == distFilter.selDC.toInt))
        }
        case false => {
          (ele.projStatus.equalsIgnoreCase("IWO") && ele.projId == distFilter.projektID && ele.bkCode <= 2 &&
            (distFilter.orderDay.compareTo(ele.fromDt) >= 0 && distFilter.orderDay.compareTo(ele.toDt) <= 0))
        }
      }
    }
    var artAllOrderList = totalOrdLi.groupBy(_.avg)

    var mdResult = artDcStInfoMap.filter(ele => filterCriteria(ele))
    var dcLi = new ListBuffer[Int]()
    var stLi = new ListBuffer[Int]()
    val articleMD = RootApp.proxyMD.getArticleInfoMap(DateUtil.getDate(distFilter.deliveryDaySID))
    val storeMD = RootApp.proxyMD.getStoreInfoMap(DateUtil.getDate(distFilter.deliveryDaySID))
    oielb.foreach(oieEnty => {
      var artID1 = ArtVarGeb(oieEnty.art, oieEnty.variant, oieEnty.gebi)
      if (mdResult.filter(enty => { enty.avg.equals(artID1) && enty.hierLfd == oieEnty.hier_lfd }).size > 0) {
        val artDcStTreeTnty: ArtDCStoreTreeEntity = mdResult.filter(enty => { enty.avg.equals(artID1) && enty.hierLfd == oieEnty.hier_lfd }).head

        var artNo = artDcStTreeTnty.avg.artNo
        var varNo = artDcStTreeTnty.avg.varNo
        var bundleNo = artDcStTreeTnty.avg.gebNo
        var storeHielLfd = artDcStTreeTnty.hierLfd
        var dcSuppNo = artDcStTreeTnty.dcId

        /* Prepare the article id, which will be used as unique key */
        var artID = new ArtVarGeb(artNo, varNo, bundleNo)

        if (articleMD.get(artID) != None && dcMD.get(dcSuppNo) != None && storeMD.get(storeHielLfd) != None) {
          val artMDEnty = articleMD.get(artID).get
          val dcMDEnty = dcMD.get(dcSuppNo).get
          val stMDEnty = storeMD.get(storeHielLfd).get

          val merchgrp = artMDEnty.merchandiseGroup

          var subSysNo = 0; var wishQty = 0f; var assQty = 0f; var ordnr = -1; var tid = 0;
          var storeStock = 0

          /* To get the subsystem number, first fetch the sl hierlfd and get the subsys number*/
          val slHierLfdOption = getVLHierLfd(distFilter.projektID, con)
          if (slHierLfdOption != None) {
            subSysNo = getArticleSubSysNo(artNo, varNo, bundleNo, DateUtil.toSqlDate(distFilter.orderDay), slHierLfdOption.get, con).getOrElse(0)
          }

          val projArtId = artMDEnty.projektartikelId
          if (liResult.contains(artID)) {
            val artEnty = liResult.get(artID).get
            if (!dcLi.contains(dcSuppNo)) {
              //create the dc entity here
              dcLi.append(dcSuppNo)
              /* Get the available orders for current DC */
              val artOrdLi = artAllOrderList.get(artID).getOrElse(new ListBuffer()).filter(_.dcNr == dcSuppNo)
              //            val ordLi = getStockOrdersList(params.projektID, dcSuppNo, params.deliveryDaySID, artNo, varNo, bundleNo, con)

              /* Initialize with default values and do the procedure call to get moq and order factor for a new DC */
              try{
              val liMoqOrdFact = getMOQAndFactorForOM(artNo, varNo, bundleNo, slHierLfdOption.get, dcSuppNo, con)
            
              var moq = 1f; var orderFactor = false;
               moq = liMoqOrdFact._1; orderFactor = (if (liMoqOrdFact._2 == 0) false else true) 
              
              artEnty.dcEntities.append(StockAssignDCEntity(dcSuppNo, dcMDEnty.dcName, moq, orderFactor, 0, 0, 0, 0, "1", orderList = artOrdLi))
              }catch
              {
                case e:Throwable=>log.error("found an exception",e)
              }
            }
            if (!stLi.contains(storeHielLfd)) {
              /* New store, so create the store entity here */
              stLi.append(storeHielLfd)
              var newSt = StockAssignStoreEntity(dcSuppNo, stMDEnty.stNr, false, stMDEnty.stName,
                wishQty, wishQty, wishQty, wishQty, assQty, assQty, assQty, assQty, (assQty - wishQty), stMDEnty.stHierLfd, -1, -1, -1, 0f)
              addStore(artEnty, dcSuppNo, newSt)

               putOrderStoreSplitEntry(ordnr, SplitEntity(stMDEnty.stHierLfd, assQty, assQty, assQty, assQty, -1, -1), dcSuppNo, artEnty)
             /* var dcEntyOption = getDC(artEnty, dcSuppNo)
              if (dcEntyOption != None) {
                dcEntyOption.get.orderList.foreach(ordEnty => {
                   Create the new split entity relation for each dc order of this store 
                  putOrderStoreSplitEntry(ordEnty.ordNo, SplitEntity(stMDEnty.stHierLfd, assQty, assQty, assQty, assQty, -1, ordEnty.tid), dcSuppNo, artEnty)
                })
              } //end of none check.                                                  
*/            } else {
              /* To accumulate the assigned qty of a store, as it is existing and having different order number */
              addAssignedQty(artEnty, dcSuppNo, stMDEnty.stHierLfd, SplitEntity(stMDEnty.stHierLfd, assQty, assQty, assQty, assQty, -1, -1), false, -1)
            } //end of store creation     

          } else {

            dcLi.clear(); stLi.clear();

            /* Create a new article entity */
            var newArtEnty = StockAssignArticleEntity(projArtId, artMDEnty.sgNr, artNo, varNo, artMDEnty.varDescription, bundleNo, subSysNo,
              artMDEnty.articleDescription,artMDEnty.sortText, if(artGlue.getsortFullText(artNo,varNo,distFilter)!=null) artGlue.getsortFullText(artNo,varNo,distFilter) else "", artMDEnty.sizeText, artMDEnty.cntBundle, 0, 0, 0, 100f, 12f)

            /* Create the new dc for new article */
            dcLi.append(dcSuppNo)
            try{

            /* Initialize with default values and do the procedure call to get moq and order factor for a new DC */
            var liMoqOrdFact = getMOQAndFactorForOM(artNo, varNo, bundleNo, slHierLfdOption.get, dcSuppNo, con)
            var moq = 1f; var orderFactor = false;
            moq = liMoqOrdFact._1; orderFactor = (if (liMoqOrdFact._2== 0) false else true) 
         
            /* Get the available orders the current DC, and create an entity */
            val artOrdLi = artAllOrderList.get(artID).getOrElse(new ListBuffer()).filter(_.dcNr == dcSuppNo)

            var dcEntyNew = StockAssignDCEntity(dcSuppNo, dcMDEnty.dcName, moq, orderFactor, 0, 0, 0, 0, "1", orderList = artOrdLi)
            newArtEnty.dcEntities.append(dcEntyNew)
 }
            catch{
              case e:Throwable=>log.error("found ana error",e)
            }
            /* Create a new store */
            stLi.append(storeHielLfd)
            var newSt = StockAssignStoreEntity(dcSuppNo, stMDEnty.stNr, false, stMDEnty.stName,
              wishQty, wishQty, wishQty, wishQty, assQty, assQty, assQty, assQty, (assQty - wishQty), stMDEnty.stHierLfd, -1, -1, -1, 0f)
            addStore(newArtEnty, dcSuppNo, newSt)
            
             putOrderStoreSplitEntry(ordnr, SplitEntity(stMDEnty.stHierLfd, assQty, assQty, assQty, assQty, -1, -1), dcSuppNo, newArtEnty)

          /*  dcEntyNew.orderList.foreach(ordEnty => {
               Create the new split entity relation for each dc order of this store 
              putOrderStoreSplitEntry(ordEnty.ordNo, SplitEntity(stMDEnty.stHierLfd, assQty, assQty, assQty, assQty, -1, ordEnty.tid), dcSuppNo, newArtEnty)
            })*/

            liResult += (artID -> newArtEnty)

          }

        }
      }

    })
    
      /* The following operations are handled here 
       * 1. Set the distributed orders list even though they are not selected, to know whether the distribution exists in DB for given order 
       * 2. Filter the DC order list, only selected orders will be the part of dc entity orderList attribute */
          liResult.values.foreach(artEnty => {
            artEnty.dcEntities.foreach(dcEnty => {
              dcEnty.distOrderNos_=(dcEnty.ordStMap.keys.toList)

            val supplierQty =   dcEnty.ordStMap.contains(-1) match {
                case true => {dcEnty.ordStMap.get(-1).get.foldLeft(0f)(_+_.dist1)}
                case false => {0f}
              }
              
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
              if(distFilter.distType ==RootAppConstants.BBST_TYP && dcEnty.distOrderNos.contains(-1))dcEnty.orderList.+=(StockOrderEntity(artEnty.avg,dcEnty.dcno,-1,0,0,-1,today,-1,supplierQty,supplierQty,supplierQty,-1,0,true))
              if (orgNoOfOrders > selOrds.size) dcEnty.canSelAddlStock_=(true)
            })
          })

          /* For newly created orders */ 
          (liResult.get(oige.avg).isDefined) match { 
            case true => {
              val article = liResult.get(oige.avg).get
              article.dcEntities.foreach(dc => {
                val artDcOrdLi:ListBuffer[StockOrderEntity] = ListBuffer()
                  
                artDcOrdLi.appendAll(totalOrdLi.filter(_.dcNr == dc.dcno)) 
                  
                artDcOrdLi.foreach(ord => {
                  (isOrderExists(dc.orderList, ord.ordNo)) match {                    
                    case false => {
                      /* Get the new split entities, either from MD or for existing store of that DC */
                      ord.setChangeType(StateChangeType.ADD)
                dc.ordStMap.+=(ord.ordNo -> getSplitEntitesForNewOrder(dc, ord))
                ord.isSelected_=(true)
                dc.orderList.append(ord)
                dc.isCalcRequired_=(true)
                    }
                    
                    case true => /* Order is already exists, nothing to do */
                  }
                })
              })
              
              article.evaluateCalcFields
              article.setChangeType(StateChangeType.UPDATE)
              
            }//end of case true
            case false => log.error("Unable to sync with newly created orders:" + oige.avg)
          }//end of newly created orders logic. 
    }
    
        catch
              {
                case e:Throwable=>log.error("found an exception",e)
              }
    liResult
  }
  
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
   * To insert a new article, and will be used in add article functionality.
   */
  def insertArticleOfPRED(artEnty: StockAssignArticleEntity, filter: StockAssignSelectedEntity,execId:Long, con: Connection): Boolean = {
    var result = false
    var insertQuery: String = ""
    var deleteDistRecQuery = ""
    try {
      /* Insert header table records and get the TID back form DB */
      insertPREDRecord(artEnty, filter, con)

      /* Insert query for left table record, zb_bkz_verteilung */
      insertQuery = getInsertDistributeQuery()
      deleteDistRecQuery = stGlue.deleteStoreQuery

      /* Prepare the insert statement for zb_bkz_verteilung */
      val pstmtAdd = con.prepareStatement(insertQuery)
      val pstmtDelete = con.prepareStatement(deleteDistRecQuery)
      val pstmtOrdDistUpdate = con.prepareStatement(updateOrdDistQry)

      /* Iterate through ordStMap of DC, to re-insert the distribution records */
      artEnty.dcEntities.foreach(dcEnty => {
        /* Prepare required input data */
        val stMap = dcEnty.stEntities.groupBy(_.hier_lfd)
        val orderMap = dcEnty.orderList.groupBy(_.ordNo)
        /**If no stock orders are exist, create a dummy distribution with tid_lief null like night run*/
        if (orderMap.isEmpty && !stMap.isEmpty) {
          dcEnty.stEntities.foreach(storeEnty => {
            val isInserted = insertArtDistRecord(con, pstmtAdd,pstmtOrdDistUpdate, None, dummyDistribution, storeEnty, dcEnty, artEnty, filter,execId, "ADD", true)
            if (!isInserted) log.error("The dummy distribution record for is not INSERTED, for article:" + artEnty.avg)
          })
        } else {
        for ((ordId, lbSplitEnty) <- dcEnty.ordStMap) {
          /* Insert a dist rec for each ordid and split enty */
          val lbOrdOption = orderMap.get(ordId)
          if (lbOrdOption != None) {
            /* Get the related stock order entity */
            var stkOrderEnty = lbOrdOption.get(0)

            if (stkOrderEnty.getChangeType == StateChangeType.DELETE) {
              /* Do delete operation, to delete the records if any */
              lbSplitEnty.foreach(splitEnty => {
                /* Get the eligible sore entity */
                var stEntyOption = getStoreEnty(stMap, splitEnty.storeId)
                if (stEntyOption != None) {
                  var runBatchExec = canRunBatchExecution(lbSplitEnty, splitEnty)
                  val isDeleted = stGlue.deleteStore(pstmtDelete, splitEnty, stEntyOption.get, artEnty, runBatchExec, filter.loggedInUserID)
                  if (!isDeleted) log.debug("INSERT ART: The distribution record for split [" + splitEnty + "] is not DELETED, for article:" + artEnty.avg)
                } //end of store none check.
              })
            } else {
              /* Do delete operation first, to delete the records if any */
              lbSplitEnty.foreach(splitEnty => {
                /* Get the eligible sore entity */
                var stEntyOption = getStoreEnty(stMap, splitEnty.storeId)
                if (stEntyOption != None) {
                  var runBatchExec = canRunBatchExecution(lbSplitEnty, splitEnty)
                  val isDeleted = stGlue.deleteStore(pstmtDelete, splitEnty, stEntyOption.get, artEnty, runBatchExec, filter.loggedInUserID)
                  if (!isDeleted) log.debug("INSERT ART: The distribution record for split [" + splitEnty + "] is not DELETED, for article:" + artEnty.avg)
                } //end of store none check.
              })
              /* Loop through each split entity, and insert rec for eligible splits, zero assigned qty 
               * store splits will also be considered for insert these records can be filtered in getStoreEnty method*/
              lbSplitEnty.foreach(splitEnty => {
                /* Get the eligible sore entity */
                var stEntyOption = getStoreEnty(stMap, splitEnty.storeId, false)
                if (stEntyOption != None) {
                    val isInserted = insertArtDistRecord(con, pstmtAdd,pstmtOrdDistUpdate, Some(stkOrderEnty), splitEnty, stEntyOption.get, dcEnty, artEnty, filter,execId, "ADD", true)
                  if (!isInserted) log.error("The distribution record for split [" + splitEnty + "] is not INSERTED, for article:" + artEnty.avg)
                } //end of store none check.
              })
            }
            /* To update the remaining quantity for all orders */
            updateRemQty(stkOrderEnty.tid, artEnty.projArtId, con, filter.loggedInUserID)
          } //end of order none check.          
        } //end of ordStMap iteration.
        } //else  
      }) //end of dc loop           
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Insert operation is failed: for article:" + artEnty.avg + " Query:" + insertQuery ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Insert operation is failed: for article:" + artEnty.avg + " Query:" + insertQuery ,e)
        throw e
      }
    } finally {
      log.info("Insert operation status:" + result + " for article:" + artEnty.avg)
    } //end of try
    result
  } //end of insertArticle of type PRED
  def dummyDistribution = SplitEntity(0, 0, 0, 0, 0, 0, 0)
  
  /**Check if any Orders for article - store combination for Add and Delete Supplier/ Stock orders*/
  def getNoOfEmptyOrdsExists(con: Connection, tid: Long, proArtId: Long, tid_lief: Long): Int = {
    var ordCount = 0
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug("getNoOfOrdersExists" + ordersCheckQry(tid_lief))
      pStmt = con.prepareStatement(ordersCheckQry(tid_lief))
      pStmt.setLong(1, tid)
      pStmt.setLong(2, proArtId)
      if(tid_lief != 0)pStmt.setLong(3, tid_lief) 
      rs = pStmt.executeQuery()
      while (rs.next()) {
        ordCount = rs.getInt("no_OfRec")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getNoOfEmptyOrdsExists()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getNoOfEmptyOrdsExists()  failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    ordCount
  }
  
  /**
   * To get the sales line id by giving sales line number.
   */
  def getProjectVlXdId(projXdId: Int): Int = {
    var result: Int = -1
    val con = RootApp.datasource.getConnection()
    try {
      val pstmt = con.prepareStatement(sqlToFetchProjVlXdId)
      pstmt.setInt(1, projXdId)
      pstmt.setString(2, RootAppConstants.STATUS_IWO)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("PROJEKT_VL_XD_ID")
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Getting the project vl xd id failed for ga given proj xd id:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting the project vl xd id failed for ga given proj xd id:" ,e)
        throw e
      }
    } finally {
      log.info("For a given project xd id:" + projXdId + " The PROJEKT_VL_XD_ID is:" + result)
      if (con != null) con.close()
    } //end of try

    result
  } //end of SLID
 
  
   /**
   * To insert a new header record of into ZB_BESTELLUNG if it is not already exists with type PRED
   */
  def insertPREDRecord(parent: StockAssignArticleEntity, filter: StockAssignSelectedEntity, con: Connection): Boolean = {
    var result = false
    var insertQuery = ""
    try {
      /* Get the required insert query to insert records in zb_bestellung */
      insertQuery = getInsertPredQuery(parent)
      val pstmt = con.prepareStatement(insertQuery)
      val eksgID = getEksgId(con, filter.puar)

      parent.dcEntities.foreach(dcEnty => {
        dcEnty.stEntities.foreach(stEnty => {
          /* Check if the record is already exists in header table */
          var distTID = getDistributionTidforPRED(stEnty, filter, con)

          if (distTID == -1) {

            /** Create new tid for the DB table ZB_BESTELLUNG */
            distTID = getTid(con)

            pstmt.setInt(1, distTID)
            /* Here assign the values and insert a record for each store stEnty in header table */
            pstmt.setDate(2, DateUtil.toSqlDate(filter.orderDay))
            pstmt.setDate(3, DateUtil.toSqlDate(DateUtil.getDate(filter.deliveryDaySID)))

            /* To set the cutoff time */
            if (filter.cutOffTime != null && (filter.cutOffTime.trim().equals("1") || filter.cutOffTime.trim().equals("2"))) {
              pstmt.setInt(4, filter.cutOffTime.trim().toInt)
            } else {
              pstmt.setInt(4, 1)
            }

            pstmt.setInt(5, dcEnty.dcno)
            pstmt.setInt(6, eksgID)
            pstmt.setInt(7, getProjectVlXdId(filter.projektID))
            pstmt.setInt(8, stEnty.hier_lfd)
            pstmt.setInt(9, RootApp.vl_HierLfd)

            /* To set the maintenance fields */
            pstmt.setString(10, filter.loggedInUserID)
            pstmt.setTimestamp(11, DateUtil.utilDateToSqlTimestamp())
            pstmt.setString(12, filter.loggedInUserID)
            pstmt.setTimestamp(13, utilDateToSqlTimestamp())
            pstmt.setInt(14, filter.projektID)

            /* To execute the query to insert a record*/
            pstmt.execute()

          } //end of header record existence check 

          /* Set the tid of header table, to store entity which is required 
           * to insert the child records in left table */
          stEnty.tid_=(distTID)
        })
      })
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("insertPREDRecord is failed for Article:" + parent.avg + " Query:" + insertQuery ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertPREDRecord is failed for Article:" + parent.avg + " Query:" + insertQuery ,e)
        throw e
      }
    } finally {
      log.debug("insertPREDRecord for Article[" + parent.avg + "] status:" + result)
    } //end of try

    result
  } //end of insertPREDRecord 
  
   /**
   * Convert the java.util.Date to java.sql.Timestamp.
   * @param utilDate the time.
   * @return the converted time.
   */
  def utilDateToSqlTimestamp(utilDate: java.util.Date = new Date()): java.sql.Timestamp = {
    new java.sql.Timestamp(utilDate.getTime())
  } // end of utilDateToSqlTimestamp

 /**
   * To update the remaining quantity of a stock order in ZB_LIEF_BESTELLUNG
   * @return true - if operation is success, false otherwise.
   */
  def updateRemQty(tid: Int, artId: Int, con: Connection, logInUser: String): Boolean = {
    var result = false
    //  The distribution should be update to new table with new stock order and ther will no update to old table
    try {
      var pstmt = con.prepareStatement(updateOrdersStmt)
      /* Set the input parameters */
      pstmt.setString(1, logInUser)
      pstmt.setTimestamp(2, utilDateToSqlTimestamp())
      pstmt.setInt(3, tid)
      pstmt.setInt(4, artId)
      pstmt.executeUpdate()

      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Update remaining stock is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Update remaining stock is failed:" ,e)
        throw e
      }
    } finally {
      log.debug("Query to update rem.stock:" + updateOrdersStmt)
      log.debug(" Params rem.stock: (distqty, tid, artno, var, bundno)" + tid + ", " + artId )

      log.info("Update remaining stock for order no" + result)
    } //end of try

    result
  } //end of updateRemQty

  
  
  /**
   * To insert a new record of into ZB_BKZ_VERTEILUNG
   */
  def insertArtDistRecord(con: Connection, pstmt: PreparedStatement, pstmtUPd: PreparedStatement,stkOrderEnty: Option[StockOrderEntity], spEnty: SplitEntity,
    stEnty: StockAssignStoreEntity, dcEnty: StockAssignDCEntity, artEnty: StockAssignArticleEntity,
    filter: StockAssignSelectedEntity, execId:Long,changeType: String, canExecute: Boolean): Boolean = {
    var result = false

    try {
      val tidLief:Long = if (stkOrderEnty == None) 0 else   stkOrderEnty.get.tid
      
      
      
      if(stEnty.tid != -1 && getNoOfEmptyOrdsExists(con,stEnty.tid, artEnty.projArtId,tidLief) != 0)
      {
        if(tidLief != 0){
        pstmtUPd.setLong(1, tidLief)
      pstmtUPd.setFloat(2, spEnty.dist1)
      pstmtUPd.setFloat(3, spEnty.dist2)
      pstmtUPd.setFloat(4, spEnty.dist3)
      pstmtUPd.setFloat(5, spEnty.dist4)
      pstmtUPd.setInt(6, 1) //export_nummer need to know about this 0
      pstmtUPd.setString(7, "NEW") //STATUS_EXPORT_STORE status
      pstmtUPd.setString(8, "NEW") //STATUS_EXPORT_MDLS status
      pstmtUPd.setString(9, filter.loggedInUserID)
      pstmtUPd.setInt(10, if (stkOrderEnty.get.isSelected) 1 else 0) //BESTELLUNG_ZUGEORDNET
      pstmtUPd.setLong(11, execId)
      pstmtUPd.setLong(12, stEnty.tid)
      pstmtUPd.setInt(13, artEnty.projArtId)
      pstmtUPd.setLong(14, tidLief)
      
      pstmtUPd.executeUpdate()
        }
        
      }
      else {
      /* Here assign the values and insert a record for each store and order combination 
       * One store might have different orders, then different records will be added,
       * but for this method we will always get only one order and one store, so one record will be added. */
      if (stEnty.tid == -1) pstmt.setLong(1, getNextSequenceValue(newTIDQuery, con))
      else pstmt.setLong(1, stEnty.tid)
      /* tid_lief will added below from order entity */

      pstmt.setInt(3, artEnty.artNo)
      pstmt.setInt(4, artEnty.varNo)
      pstmt.setInt(5, artEnty.bundleNo)
      pstmt.setInt(6, artEnty.subSysNo)

      pstmt.setFloat(7, stEnty.wishQty1)
      pstmt.setFloat(8, stEnty.wishQty2)
      pstmt.setFloat(9, stEnty.wishQty3)
      pstmt.setFloat(10, stEnty.wishQty4)

      pstmt.setFloat(11, spEnty.dist1)
      pstmt.setFloat(12, spEnty.dist2)
      pstmt.setFloat(13, spEnty.dist3)
      pstmt.setFloat(14, spEnty.dist4)

      pstmt.setNull(15, java.sql.Types.FLOAT) //LETZTE_GES_MENGE

      pstmt.setInt(16, 0) //MARKT_BESTELL_POS_1
      pstmt.setInt(17, 0)
      pstmt.setInt(18, 0)
      pstmt.setInt(19, 0)

      pstmt.setLong(20, stEnty.storeOrdNum) //MARKT_BESTELL_NR_1
      pstmt.setInt(21, 0)
      pstmt.setInt(22, 0)
      pstmt.setInt(23, 0)

      if (stkOrderEnty == None) {
        pstmt.setNull(2, java.sql.Types.INTEGER)
      } else {
        pstmt.setInt(2, stkOrderEnty.get.tid)
      }
      /* Get moq and factor 24 and 25 here */
      if (changeType.equalsIgnoreCase("ADD")) {
        //Redesign change
        /*if(stkOrderEnty == None ) {
          pstmt.setNull(24, java.sql.Types.FLOAT)   //Moq
          pstmt.setNull(25, java.sql.Types.INTEGER) //Factor
           Remove this alter
          log.debug(" 24:" + liMoqFact(0).asInstanceOf[Float] + " 25:" + liMoqFact(1).asInstanceOf[Int]) 
        } else {*/
        /* Get the moq and factor of a DC for a given article */
        val liMoqFact = getMoqAndFactor(dcEnty.dcno, artEnty.artNo, artEnty.varNo, artEnty.bundleNo)
        val (moq, fact) = liMoqFact.isEmpty match {
          case true => (1f, 0)
          case _ => liMoqFact.head
        }
        pstmt.setFloat(24, moq) //Moq
        pstmt.setInt(25, fact) //Factor
      } else {
        pstmt.setFloat(24, dcEnty.moq)
        pstmt.setInt(25, if (dcEnty.orderFactor) 1 else 0)
      }

      pstmt.setInt(26, 0)
      pstmt.setInt(27, 0)
      pstmt.setInt(28, 1)
     /* if(filter.distType == RootAppConstants.BBST_TYP) pstmt.setString(29, RootAppConstants.STATUS_NEW) else pstmt.setString(29, RootAppConstants.STATUS_INITIAL)
      if(filter.distType == RootAppConstants.BBST_TYP) pstmt.setString(30, RootAppConstants.STATUS_NEW) else pstmt.setString(30, RootAppConstants.STATUS_INITIAL)*/
      pstmt.setString(29, RootAppConstants.STATUS_NEW)
      pstmt.setString(30, RootAppConstants.STATUS_NEW)
      /* To set the maintenance fields */
      pstmt.setString(31, filter.loggedInUserID)
      pstmt.setTimestamp(32, utilDateToSqlTimestamp())
      pstmt.setString(33, filter.loggedInUserID)
      pstmt.setTimestamp(34, utilDateToSqlTimestamp())
      pstmt.setInt(35, artEnty.projArtId)
      pstmt.setInt(36, if (stkOrderEnty != None && stkOrderEnty.get.isSelected) 1 else 0) //BESTELLUNG_ZUGEORDNET
      pstmt.setLong(37,execId)

      /* Remove this alter  
      log.debug("1:" + st.tid + " 2:" + st.tid_lief + " 3:" +  art.artno + " 4:" + art.varno + " 5:" + art.bundleNumber + " 6:" + art.subsysNumber)
      log.debug(" 7:" + st.target + " 11:" + st.actual)     
      log.debug(" 31:" +  filter.loggedInUserID)*/

      /* To execute the query to insert a record*/
      pstmt.addBatch() //pstmt.execute()                
      if (canExecute) {
        pstmt.executeBatch()
        if(pstmtUPd != null) pstmtUPd.executeBatch()
      }
      }

      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("insertArtDistRecord is failed for TID:" + stEnty.tid + ", Store :" + stEnty.sid + " and Article:" + artEnty.avg ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertArtDistRecord is failed for TID:" + stEnty.tid + ", Store :" + stEnty.sid + " and Article:" + artEnty.avg ,e)
        throw e
      }
    } finally {
      log.debug("insertArtDistRecord for TID:" + stEnty.tid + " and Article:" + artEnty.avg + " status:" + result)
    } //end of try
    result
  } //end of insertArtDistRecord 
  
  
  def getArticles4Rush(puar: Int, oielb: ListBuffer[OIEntity], con: Connection): HashMap[(Option[Int], Int, Date), ListBuffer[OMXDArticleEntity]] = {
    /** Group the articles by by supplier number, Dc and delivery date*/
    val supDcDeldayMap = oielb.groupBy(ele => (ele.suppNo, ele.dcNr, ele.delDay))
    var mdResult = ListBuffer[ArticleInfoEntity]()
    val utilGlue = Some(new OMUtilGlue())
    var rushArts = new ListBuffer[OMXDArticleEntity]
    var mdRushArts = new ListBuffer[OMXDArticleEntity]
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    val supDCDeldayArtMap = new HashMap[(Option[Int], Int, Date), ListBuffer[OMXDArticleEntity]]()

    try{
    // supplier number is mandotory , if the supplier number is null then it will skip those records.
    supDcDeldayMap.filter(_._1._1 != None).foreach { grpEle =>

      val oieList = grpEle._2.groupBy(_.avg)
      val supDcDelday = grpEle._1
      val ArtVarGebiFunc = (mdEle: ArtVarGeb) => {

        oieList.contains(mdEle)
      }

      mdResult = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(supDcDelday._3).values.toList).filter(_.eksg == puar).filter { ele => ArtVarGebiFunc(ele.avg) }

    
      if (mdResult.size > 0) mdResult = applySupplierFilter(mdResult, supDcDelday._1.get, supDcDelday._3)

      if (mdResult.size > 0) mdRushArts = transformFromMDToEntyList(mdResult, supDcDelday._1.get, utilGlue.get, supDcDelday._3)

      log.debug(" getArticles4Rush ()=> RushArts size:" + mdRushArts.size)

      //already distributed articles for RUSH  which are in NEW status  
      rushArts = getXDockArticles(supDcDelday._2, supDcDelday._3, supDcDelday._1.get)
      log.debug(" rushArts1:" + rushArts.size)

      //If an avg and ordNr contians in both list then consider only the article from distributed list
      val existNewLi = rushArts.map(ele => (ele.avg)).toList
      rushArts.++=(mdRushArts.filter(ele => !(existNewLi.contains(ele.avg))))
      log.debug(" rushArts2:" + rushArts.size)

      if (rushArts.size > 0) setDCMOQAndFactor(rushArts, supDcDelday._2, utilGlue, con)
      log.debug("After setDCMOQAndFactor ...Call=>")

      //set the additional  article information 
      if (rushArts.size > 0) buildArtDcStRelation(rushArts, supDcDelday._3, utilGlue, supDcDelday._2, grpEle._2, con)

      //set split information at store level and article level   
      log.debug("Start setIsSplitAllowedAndMaxSplitInfo ...Call=>")

      if (rushArts.size > 0) setIsSplitAllowedAndMaxSplitInfo(rushArts, utilGlue, con)
      log.debug("End setIsSplitAllowedAndMaxSplitInfo ...  Call=>")

      //liResult.+=(oiEle._1->rushArts)

      supDCDeldayArtMap.+=(supDcDelday -> rushArts)

    }
    }catch{
      case ex:Exception => log.error("error occured in getArticles4Rush1")
    }

    supDCDeldayArtMap
  }
  
  
  
   /*set  the split information at store level and maximum store level spits allowed*/
  def setIsSplitAllowedAndMaxSplitInfo(artLi: ListBuffer[OMXDArticleEntity],utilGlue: Some[OMUtilGlue], con: Connection) = {
    try {
      artLi.foreach(eleArt => {
        eleArt.stores.foreach(stEle => {
          val split = utilGlue.get.getIsSplitAllowed(stEle.hier_lfd)
            val isSplitAllowed = (if (split == 0) false else true)
            stEle.isSplitAllowed_=(isSplitAllowed)
            if (isSplitAllowed) {
              val maxSpiltAllowed = utilGlue.get.getMaxSplitAllowed(eleArt.avg)
              stEle.maxSplitAtArtLevel_=(maxSpiltAllowed)
            }
        }) // end of store loop  
      }) // end of article
    } catch {
      case sqlE: SQLException => {
        log.error(" setIsSplitAllowedAndMaxSplitInfo() failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" setIsSplitAllowedAndMaxSplitInfo() failed:" ,e)
        throw e
      }
    } finally {
    } //end of finally
  } // end of setIsSplitAllowedAndMaxSplitInfo 

  
    /* Update MOQ and FACTOR for the DC and article */
  def setDCMOQAndFactor(lbArtEnt: ListBuffer[OMXDArticleEntity],dcNo:Int,utilGlue: Some[OMUtilGlue], con: Connection): Unit = {
    try {
      lbArtEnt.foreach(eleArt => {
        /*Getting  moq and factor for  the DC and article*/
        val liMoqOrdFact = utilGlue.get.getDCMOQAndFactor (eleArt.avg,dcNo)
        var moq = 1f; var orderFactor = false;
        if(liMoqOrdFact != (0,0) ) moq= liMoqOrdFact._1 ;  orderFactor = (if (liMoqOrdFact._2 == 0f) false else true)
        eleArt.dcMoq_=(moq)
        eleArt.dcOrdFactor_=(orderFactor)
      }) // end of article
      
    } catch {
      case sqlE: SQLException => {
        log.error(" setDCMOQAndFactor() failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setDCMOQAndFactor() failed:" ,e)
        throw e
      }
    } finally {
    } //end of finally
  } // end of setDCMOQAndFactor


  
    /*  preparing the store list from artilce ,DC and store relation and assigning to article*/
  def buildArtDcStRelation(artLi: ListBuffer[OMXDArticleEntity],delDate:Date,utilGlue:Some[OMUtilGlue],dcNo:Int, oielb: ListBuffer[OIEntity],con: Connection): ListBuffer[ArtVarGeb] = {
    val missingArt = new ListBuffer[ArtVarGeb]()
     val isNewDist=true
    try {
      /*get all the store which are in island */
      val lbStCatagory = utilGlue.get.getIslandStores(con)

      var storeInfoGlue: StoreInfoGlue = new StoreInfoGlue()
    val storeMD = storeInfoGlue.getAllStoresInfoMap(delDate)

      var  artDcStInfoMap = List[ArtDCStoreTreeEntity]()
      var  mdResult=List[ArtDCStoreTreeEntity]()
   
     
         artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(delDate)
         mdResult = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2 ))
     

    artLi.foreach(artEle => {
        var lbSt = new ListBuffer[OMXDStoreEntity]
        
      /*get the list of article/dc/store relation for the each matching distributed article */
      var liSt4ArtDc = mdResult.filter(ele => ele.avg == artEle.avg && ele.dcId == dcNo && ele.projId == artEle.projId )
      
     /* Restricting the stores for the rush orders if the supllier is paxd and is not new distribution*/
       if( paxdSupList.contains(artEle.suppNo) && !isNewDist)  {
      val storeid=getStorehier_lfd(artEle, con)
      liSt4ArtDc = liSt4ArtDc.filter(_.hierLfd==storeid)
      if(liSt4ArtDc!=null && liSt4ArtDc.length>1)
      liSt4ArtDc=  liSt4ArtDc.take(1)
      }
       
        oielb.foreach{ strEle =>{
          var artID1 = ArtVarGeb(strEle.art, strEle.variant, strEle.gebi)
      
          
           if (liSt4ArtDc.filter(enty => { enty.avg.equals(artID1)&& enty.hierLfd == strEle.hier_lfd }).size > 0) {
        val artDcStTreeTnty: ArtDCStoreTreeEntity = liSt4ArtDc.filter(enty => { enty.avg.equals(artID1)&& enty.hierLfd == strEle.hier_lfd  }).head

        var artNo = artDcStTreeTnty.avg.artNo
        var varNo = artDcStTreeTnty.avg.varNo
        var bundleNo = artDcStTreeTnty.avg.gebNo
        var storeHielLfd = artDcStTreeTnty.hierLfd
        var dcSuppNo = artDcStTreeTnty.dcId
        var ordQty=0f

         var artID = new ArtVarGeb(artNo, varNo, bundleNo)
        
        /*setting store name and store id */
          var stName = ""
          var stNr = 0

             storeMD.contains(storeHielLfd) match {
            case true => {
              stName = storeMD.get(storeHielLfd).get.stName
              stNr = storeMD.get(storeHielLfd).get.stNr
            }
            case false => {
              log.info("The store hierlfd "+storeHielLfd+" related record is not available in the StoreMD ")
              val storeInfo = getStoreIDByHierlfd(storeHielLfd, con)
              if (storeInfo._1 != 0) { stNr = storeInfo._1; stName = storeInfo._2 }

            }
          }
        if(strEle.ordQty!=0)
        {
         ordQty=  UFMUtils.getRounded2MOQWithFactor(strEle.ordQty,artEle.dcMoq,artEle.dcOrdFactor)
        }
         val storeEnty = OMXDStoreEntity(stNr, stName, 0l, true, 0f,ordQty , 0f, 0f, 0f,  "ADD", storeHielLfd)
         
          val lbMatchedSt = artEle.stores.filter(_.hier_lfd ==storeHielLfd)
          if (!lbMatchedSt.isEmpty) {
            val stEle = lbMatchedSt.head
            storeEnty.distQty1_=(stEle.distQty1); storeEnty.distQty2_=(stEle.distQty2)
            storeEnty.distQty3_=(stEle.distQty3); storeEnty.distQty4_=(stEle.distQty4)
            storeEnty.tid_=(stEle.tid); storeEnty.tid_lief_=(stEle.tid_lief)
            storeEnty.orgDistQty_=(stEle.orgDistQty); storeEnty.salesOrdNo_=(stEle.salesOrdNo)
            storeEnty.distUpdStatus_=(stEle.distUpdStatus)
          }
          lbSt.append(storeEnty)
/*To update the price for an Article*/
if(strEle.ordPrice!=0)artEle.ufmOrdPrice_=(strEle.ordPrice)
        }
          
  
          }
        }
             
                /*if no store exist for an article remove the article from article list */
      if (lbSt.isEmpty) {
        artLi.-=(artEle)
        missingArt.append(artEle.avg) 
      } else {
        val divQty = artEle.stores.filterNot(ele => lbSt.map(_.hier_lfd).contains(ele.hier_lfd)).foldLeft(0f)(_+_.orgDistQty)
        artEle.stores.clear();
        artEle.stores.appendAll(lbSt.sortBy(ele => ele.sid))
        artEle.stores.foreach(_.divQty_=(divQty))

          /*setting store category i.e where ISLAND/ MAIN Land store  */
          artEle.stores.foreach(stEle => {
            val tplOpt = lbStCatagory.filter(_._2 ==  stEle.hier_lfd).headOption
            tplOpt.isDefined match {
              case true => {  stEle.isIslandSt_=(true) ; stEle.stGrId_=(tplOpt.get._1) }
              case false => /*it is main land store */
            } // end of match 
          })
      }
       
    })
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDReadGlue() => buildArtDcStRelation () failed :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDReadGlue() =>  buildArtDcStRelation ()   failed :" ,e)
        throw e
      }
    } finally {

    } //end of try      
    missingArt
  } // end of buildArtDcStRelation 
  
   /**
   * To add the supplier entities to the filtered 
   * artikel entities [ArtVarGeb  StkOrdSupplierEntity] 
   */
  /**To get the Store number and store name by store hierlfd  */
  def getStoreIDByHierlfd(hierlfd: Int, con:Connection) = {
    var rs: java.sql.ResultSet = null
    var pStmt:PreparedStatement = null 
    var store = 0
    var storeName = ""
    try {
      pStmt  = con.prepareStatement(getStoreIDQry)
      /* set the input values */
      pStmt.setInt(1, hierlfd)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        store = rs.getInt("bkz")
        storeName = rs.getString("bname")
      } //end of while  

    } catch {
      case sqlE: SQLException => {
        log.error("  getStoreIDByHierlfd()  failed:" , sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" getStoreIDByHierlfd()  failed:" , e)
        throw e
      }
    } finally {
      if(pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    (store,storeName)
  } //end of getStoreIDByHierlfd 
  
   
  
  
    def getStorehier_lfd(artEle:OMXDArticleEntity, con:Connection):Int=
  {
    var hier_lfd:Int=0
    try
    {
     var prstIns = con.prepareStatement(StoreQry)
  
       prstIns.setLong(1, artEle.ordNo)
       val rs = prstIns.executeQuery()
       while(rs.next())
       {
          hier_lfd = rs.getInt("hier_lfd")
  
       }
    }
    catch {
      case sqlE: SQLException => {
        log.error("Database error, Unable to get the data" , sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Unable to get the data " , e)
        throw e
      }
    } 
   
    
    hier_lfd
  }
  

  
 /**
   * set the article information like article desc , sg nr, cbbnr etc..from "In Memory Data"
   */
  def setArticleInfo(artLi: ListBuffer[OMXDArticleEntity],delDate:Date, puar:Int, utilGlue: Some[OMUtilGlue], con: Connection): Unit = {
    var prst: PreparedStatement = null
    var artMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    var projIsSplitAllowedMap = HashMap[Int, Boolean]().empty
    
            /* Get the In Memory Article Information */
        try {
          artMD = RootApp.proxyMD.getArticleInfoMap(delDate)
      
      /* Get the assortment related, is split allowed value in a map */
      val projects = utilGlue.get.getProjects(puar, Some(delDate))
      //projIsSplitAllowedMap  = (projects map { proj => (proj.proId.toInt, proj.isSplitAllowed) } toMap)
      
      projIsSplitAllowedMap = HashMap(projects map {proj => (proj.proId.toInt, proj.isSplitAllowed)} : _*)
      
        } catch {
          case e: Exception => {
        throw new Exception("  In memory data not loaded.Please contact Administrator....")
          }
    }
    artLi.foreach(artEle => {
      if (artMD.contains(artEle.avg)) {

        artEle.artDesc = (artMD.get(artEle.avg).get.articleDescription)
        artEle.subSysNo_=((artMD.get(artEle.avg).get.subSysNr))
        artEle.sgNr_=((artMD.get(artEle.avg).get.sgNr))
        artEle.cbb_=((artMD.get(artEle.avg).get.cntBundle))
        artEle.merchGrp_=((artMD.get(artEle.avg).get.merchandiseGroup))
        /*if projId not exists in stoc order then assign from "IN MEMORY " */
        ( artEle.projId > 0l ) match {
          case false => artEle.projId_=(artMD.get(artEle.avg).get.projId)
          case _ => /*nothing to do */
        }        
        artEle.sortText_=(artMD.get(artEle.avg).get.sortText)
        artEle.sizeText_=(artMD.get(artEle.avg).get.sizeText)
        artEle.projArtId_=(artMD.get(artEle.avg).get.projektartikelId) 
        
        /* Set isSplitAllowed value to an article */
        artEle.isSplitAllowed_=(projIsSplitAllowedMap.get(artEle.projId.toInt).getOrElse(false)) 
      } else {
        try {
          prst = con.prepareStatement(artInfoQry.toString())

          prst.setInt(1, RootApp.vl_HierLfd)
          prst.setInt(2, artEle.art)
          prst.setInt(3, artEle.variant)
          prst.setInt(4, artEle.gebi)
          prst.setDate(5, DateUtil.toSqlDate(delDate))
          prst.setDate(6, DateUtil.toSqlDate(delDate))
          prst.setDate(7, DateUtil.toSqlDate(delDate))
          

          val rs = prst.executeQuery()
          while (rs.next()) {
            val artDesc = rs.getString("artDesc")
            val content_bundle = rs.getInt("content_bundle")
            val sgNr = rs.getInt("sgNr")
            val subsys = rs.getInt("subsys")
            val sorttext = rs.getString("sorttext")
            val sizetext = rs.getString("sizetext")

            artEle.artDesc = (artDesc)
            artEle.subSysNo_=(subsys)
            artEle.sgNr_=(sgNr)
            artEle.cbb_=(content_bundle)
            artEle.sortText_=(sorttext)
            artEle.sizeText_=(sizetext)
          } // end of while loop
          if (rs != null) rs.close()
        } catch {
          case sqlE: SQLException => {
            log.error("setArticleInfo  failed:" ,sqlE)
            throw sqlE
          }
          case e: Throwable => {
            log.error("setArticleInfo  failed:" ,e)
            throw e
          }
        } finally {
          if (prst != null) prst.close()
        } //end of try

      } // end of else 
         try {
          prst = con.prepareStatement(artPromoInfo.toString())

          prst.setInt(1, artEle.art)
          prst.setInt(2, artEle.variant)
          prst.setInt(3, artEle.gebi)
          prst.setDate(4, DateUtil.toSqlDate(delDate))

          val rs = prst.executeQuery()
          if (rs.next()) {
            val promo = rs.getString("promotion")
            artEle.promo = Option(promo).getOrElse("")
          } // end of while loop
          if (rs != null) rs.close()
        } catch {
          case sqlE: SQLException => {
            log.error("setArticleInfo  failed:" ,sqlE)
          }
          case e: Throwable => {
            log.error("setArticleInfo  failed:" ,e)
          }
        } finally {
          if (prst != null) prst.close()
        } //end of try
   }) // end of article loop      

  } // end  setArticleInfo
  
  
   
  
    val omStFunc = (omfEnty: OMXDFlatEntity) => OMXDStoreEntity(0, "", omfEnty.salesOrdNo, true, omfEnty.orgDistQty, omfEnty.distQty1, omfEnty.distQty2, omfEnty.distQty3, omfEnty.distQty4, omfEnty.distUpdStatus, omfEnty.stHierLfd, omfEnty.tid, omfEnty.tid_lief)
  
  val omArtWithStFunc = (omsdfEnty: OMXDArticleEntity, liFlatEnty: List[OMXDFlatEntity]) => { omsdfEnty.stores_=(ListBuffer().++=:(liFlatEnty.map(omStFunc(_))))
    (liFlatEnty.headOption != None) match { case true => omsdfEnty.projId_=(liFlatEnty.head.projId);omsdfEnty.ordType_=(liFlatEnty.head.ordType); case _ => /**/} 
     omsdfEnty 
     }
  
  
  
  
  
  def applySupplierFilter(artLi: ListBuffer[ArticleInfoEntity], suppNo: Int, delday:java.util.Date): ListBuffer[ArticleInfoEntity] = {
    var result = ListBuffer[ArticleInfoEntity]()

    val con: Connection = RootApp.datasource.getConnection()
    var prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    var prstTempIns: PreparedStatement = null
    var prst: PreparedStatement = null
    con.setAutoCommit(false)

    try {
      /** Inserting filtered articles into temp table and joining with the article supplier master data tables */
      artLi.foreach(art => {
        prstIns.setInt(1, art.artno)
        prstIns.setInt(2, art.varno)
        prstIns.setInt(3, art.gbno)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /** Insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.*/
      val tempInsQry = getTempArtVarGebiSuppQuery() + getTempAVGSuppQryWhereClause(suppNo)
      prstTempIns = con.prepareStatement(tempInsQry)
      log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)

      log.debug("Start  tempArtVarGebiSuppQuery...Call=>" + System.currentTimeMillis())
      prstTempIns.execute()
      log.debug("End  tempArtVarGebiSuppQuery...  Call=>" + System.currentTimeMillis())

      /** Prepare the artikel and supplier query by taking the selected input */
      val artSuppQuery = getArtSuppQryHead()   + getSuppFilterClauss 

      log.debug("Query for Article  Supplier from master tables Info:" + artSuppQuery)
      val prst = con.prepareStatement(artSuppQuery.toString())

      log.debug("Start  artSuppQuery ...Call=>" + System.currentTimeMillis())
      
      prst.setDate(1, DateUtil.toSqlDate(delday))
      prst.setInt(2, suppNo)
      prst.setDate(3, DateUtil.toSqlDate(delday))
      
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {

        var artNr = rs.getInt("artNr")
        var varNr = rs.getInt("varNr")
        var gebiNr = rs.getInt("gebiNr")
        result.appendAll(artLi.filter(_.avg == ArtVarGeb(artNr, varNr, gebiNr)))

      } //end of while

      if (rs != null) rs.close()
      if(con != null)con.commit

    } catch {
      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:" ,sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Exception => {
        log.error("getArtSuppList for a given filter criteria is failed:" ,e)
        throw e
      }
    } finally {
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (con != null) con.close()
    } //end of try

    result
  } //end of applySupplierFilter 
  
  
  def transformFromMDToEntyList(artResult: ListBuffer[ArticleInfoEntity],supNo:Int,utilGlue:OMUtilGlue,delday:Date) = {
    var result = ListBuffer[OMXDArticleEntity]()
    var suppName = ""
   try{
      /*get the supplier name by providing suppNo*/
      suppName = utilGlue.getSuppName(supNo)
    
    
    log.debug("  filterEnty.get.supName: "+ suppName)
    /**convert the Article info to OMXDArticleEntity entity*/
    if (artResult.size > 0) result = artResult.map(ele =>{ val OmEnty= OMXDArticleEntity(ele.sgNr, ele.artno, ele.varno, ele.gbno, 0f, 0l, 1f, false, 1f, false, "", "", delday,DateUtil.getCurrentDate(),  delday, DateUtil.getCurrentDate(), supNo, suppName, ele.projektartikelId, -1, 0f)
      OmEnty.projId_=(ele.projId)
      OmEnty.subSysNo_=(ele.subSysNr)
      OmEnty
    })
   }
    catch {
     
      case e: Exception => {
        log.error("transformFromMDToEntyList  is failed:" ,e)
        throw e
      }
    } 

    result
  } //end of transformFromMDToEntyList
  
  
  private def getXDockArticles(dcNr:Int,delDate:Date,supNr:Int): ListBuffer[OMXDArticleEntity] = {
    var lbExpDistArt = new ListBuffer[OMXDArticleEntity]
    var qry4Exp = qry4XDockArticles + "DIST.BESTELL_DAT =SYSDATE"+" AND DIST.LIEFER_DAT ="+"'"+DateUtil.getQueryDate(delDate)+"'"+"  and stoc.LAGER_LIEF_NR="+dcNr +" and stoc.lief_nr ="+supNr
    try{
 
    
    log.debug(" getXDockArticles() qry4Exp:=>" + qry4Exp)
    /*get all the flat order entities */
    var flatLb = _loadUntyped(qry4Exp, Nil,omXDMapping)
    var flatLb1=flatLb.asInstanceOf[List[OMXDFlatEntity]]
   
    log.debug(" getXDockArticles()=> before flatLb size "+flatLb.size  )
 

    lbExpDistArt = ListBuffer().++=:(flatLb1.groupBy(omArtFunc).map(ele => omArtWithStFunc(ele._1, ele._2)).toList)

  
    
    log.debug(" getXDockArticles()=> after  flatLb size "+flatLb1.size  )
    }
    catch{
      case ex:Exception=>log.error(" failed to get getXDockArticles",ex)
    }
    
    
    lbExpDistArt
  } // end of  getXDockArticles
  
   val omArtFunc = (omfEnty: OMXDFlatEntity) => {
    var enty:OMXDArticleEntity = null
     ( paxdSupList.contains(omfEnty.suppNo) )match{
      case true => {enty = OMXDArticleEntity(0, omfEnty.art, omfEnty.variant, omfEnty.gebi, omfEnty.ufmOrdPrice, 0, omfEnty.dcMoq, omfEnty.dcOrdFactor, 1, false, omfEnty.ordStatus, omfEnty.distOrdStatus, omfEnty.stocDelDay, omfEnty.stocOrdDay, omfEnty.distDelDay, 
        omfEnty.distOrdDay, omfEnty.suppNo, omfEnty.suppName, omfEnty.projArtId, 0, omfEnty.ufmOrdPrice)
    enty.oldStocDelDay = omfEnty.oldStocDelDay
    enty.orgDistDelDay = omfEnty.distDelDay
 
    
   
    }
      case false => {enty = OMXDArticleEntity(0, omfEnty.art, omfEnty.variant, omfEnty.gebi, omfEnty.ufmOrdPrice, omfEnty.ordNo, omfEnty.dcMoq, omfEnty.dcOrdFactor, 1, false, omfEnty.ordStatus, omfEnty.distOrdStatus, omfEnty.stocDelDay, omfEnty.stocOrdDay, omfEnty.distDelDay, 
        omfEnty.distOrdDay, omfEnty.suppNo, omfEnty.suppName, omfEnty.projArtId, omfEnty.tid_lief, omfEnty.ufmOrdPrice)
    enty.oldStocDelDay = omfEnty.oldStocDelDay
    enty.orgDistDelDay = omfEnty.distDelDay}
    }
    enty
  }
   
   
   
   
    def setSupplierName(lbArtEnt: ListBuffer[OMXDArticleEntity], con: Connection) = {
    try {
      var lbArtEntites = lbArtEnt 
      val supNameMap = HashMap[Int, String]()
      lbArtEntites.foreach(eleArt => {       
         val supNameKey = supNameMap.get(eleArt.suppNo)
          supNameKey match {
            case Some(x) => eleArt.suppName_=(supNameKey.get)
            case _ =>{ eleArt.suppName_=( getSuppName(eleArt.suppNo, con));supNameMap.+=(eleArt.suppNo -> eleArt.suppName)}
          }  
      }) // end of article
      
      
      lbArtEntites
    } catch {
      case sqlE: SQLException => {
        log.error(" setSupplierName() failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setSupplierName() failed:" ,e)
        throw e
      }
    } finally {
    } //end of finally
  } // end of setSupplierName
  
 
    
    
    
    /**To get the Supplier Name  */
  def getSuppName(suppNo: Int, con:Connection): String = {
    var rs: java.sql.ResultSet = null
    var pSuppNameStmt:PreparedStatement = null 
    var suppName = ""
    try {
      pSuppNameStmt  = con.prepareStatement(suppNameQry)
      /* set the input values */
      pSuppNameStmt.setInt(1, suppNo)
      rs = pSuppNameStmt.executeQuery()
      while (rs.next()) {
        suppName = rs.getString("suppName")
      } //end of while  

    } catch {
      case sqlE: SQLException => {
        log.error("  getSuppName()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" getSuppName()  failed:" ,e)
        throw e
      }
    } finally {
      if(pSuppNameStmt != null) pSuppNameStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    suppName
  } //end of getSuppName 

    
  /**
   * To get the new tid of table zb_bkz_verteilung to insert a new record
   */
  def getNextSequenceValue(query: String, con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null;

    try {
      if (con != null) {
        pstmt = con.prepareStatement(query)
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("req_seq")
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getNextSequenceValue is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getNextSequenceValue is failed:" ,e)
        throw e
      }
    } finally {
      log.debug("getNextSequenceValue ID:" + seq)
      if (pstmt != null) pstmt.close()
    } //end of try

    seq
  } //end of getTempTableSequence



/**
   * To know whether the assigned records in batch need to be executed or not.
   */
  def canRunBatchExecution(lbSplitEnty: ListBuffer[SplitEntity], splitEnty: SplitEntity): Boolean = {
    var runBatchExec = false
    val currIndex = (lbSplitEnty.indexOf(splitEnty) + 1)
    runBatchExec = ((currIndex % BATCH_SIZE == 0) || (lbSplitEnty.size == currIndex))
    runBatchExec
  }
  
  /**Get tid id by using store number */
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
        log.error("getTid()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("getTid()  failed:" ,e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    tid
  } //end of getTid

  
  def getTID4Rush(con: Connection): Long = {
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
        log.error(" OMXDCUDGlue() => getTID4Rush() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() => getTID4Rush() is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getTID 
  
 /**
   * To get the moq and factor of a given supplier and article
   * sqlToFetchMoqAndFactor
   */
  def getMoqAndFactor(suppNo: Int, artNo: Int, varNo: Int, bundNo: Int): List[(Float, Int)] = {
    var result = new ListBuffer[(Float, Int)]()

    val con = RootApp.datasource.getConnection()
    try {
      val pstmt = con.prepareStatement(sqlToFetchMoqAndFactor)
      pstmt.setInt(1, artNo)
      pstmt.setInt(2, varNo)
      pstmt.setInt(3, bundNo)
      pstmt.setInt(4, suppNo)

      /* Execute the query and get the result */
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result.append((rs.getFloat("miab_menge"), rs.getInt("vielf_kz")))
        //result.append(rs.getInt("vielf_kz"))
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getMoqAndFactor is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getMoqAndFactor is failed:" ,e)
        throw e
      }
    } finally {
      log.debug("Fetched MOQ and Factor for the given supplier:" + suppNo + ": " + result)
      if (con != null) con.close()
    } //end of try
    result.toList
  } //end of getMoqAndFactor

 /**
   * To get the required store entity,
   * Note:- Currently it will also consider the stores which are having assigned quantity zero.
   *        But this can be controlled by using isAssQtyReq variable.
   */
  def getStoreEnty(stMap: Map[Int, ListBuffer[StockAssignStoreEntity]], stId: Int, isAssQtyReq: Boolean = false): Option[StockAssignStoreEntity] = {
    var result: Option[StockAssignStoreEntity] = None
    val lbStOption = stMap.get(stId)
    if (lbStOption != None) {
      /* Get the sore entity */
      var stEnty = lbStOption.get(0)
      if (isAssQtyReq) {
        var assQty = stEnty.assQty1 + stEnty.assQty2 + stEnty.assQty3 + stEnty.assQty4
        if (assQty > 0f) result = Some(stEnty)
      } else {
        result = Some(stEnty)
      }
    } //end of none check.

    result
  } //end of getStoreEnty 

  /**Get EksgId by using puar */
  def getEksgId(con: Connection, puar: Int): Int = {
    val pStmt = con.prepareStatement("select eksg_xd_id from zb_eksg_xd where eksg = ?")
    var rs: java.sql.ResultSet = null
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
        log.error("getEksgId() operation is  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    eksgId
  } //end of getEksgId

 /**
   * To get the tid from zb_bestellung for Type 'PRED'
   */
  def getDistributionTidforPRED(stEnty: StockAssignStoreEntity, filter: StockAssignSelectedEntity, con: Connection): Int = {
    var result: Int = -1

    try {
      val pstmt = con.prepareStatement(sqlToGetDistributionTid)
      pstmt.setString(1, RootAppConstants.PRED_TYP)
      pstmt.setDate(2, DateUtil.toSqlDate(filter.orderDay))
      pstmt.setDate(3, DateUtil.toSqlDate(DateUtil.getDate(filter.deliveryDaySID)))
      pstmt.setInt(4, getProjectVlXdId(filter.projektID))
      pstmt.setInt(5, stEnty.dcNumber)
      pstmt.setInt(6, stEnty.hier_lfd)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("tid")
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Getting the tid of a newly added store is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting the tid of a newly added store is failed:" ,e)
        throw e
      }
    } finally {
      log.debug("For a given sotore:" + stEnty + " the Tid is:" + result)
    } //end of try
     result
  } //end of SLID

  
  /**
   * To get the split entities list buffer for a selected article.
   */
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
   * To know whether the given order number is exists in a given list.
   */
  def isOrderExists(lbStockOrderEnty: ListBuffer[StockOrderEntity], orderNo: Int): Boolean = {
    lbStockOrderEnty.filter(_.ordNo == orderNo).size > 0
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
   * To get the moq and order factor of a DC, will be used in saving a newly added article in add article functionality
   */
 
  def getMOQAndFactorForOM(artNo: Int, varNo: Int, bundleNo: Int, storeHielLfd: Int, dcSuppNo: Int, con: Connection):(Float,Int) = {
    log.debug("Params For MOQ And Factor artNo:" + artNo + " varNo:" + varNo + " bundleNo:" + bundleNo + " storeHielLfd" + storeHielLfd + " dcSuppNo:" + dcSuppNo)
    var moq = 1f
    var factor = 1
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
      stmt.registerOutParameter(7, java.sql.Types.FLOAT)
      stmt.registerOutParameter(8, java.sql.Types.INTEGER)

      /* Execute the procedure call */
      stmt.execute();

      /* Fetch the result from the out parameters */
       moq = stmt.getFloat(7)
       factor = stmt.getInt(8)

      
    } catch {
      case e: Exception => log.error("" ,e)
    }

    (moq,factor)
  } //end of getMOQAndFactor
  /**
   * Get available stock orders
   */
  def getStockOrders(oigEnty: OIGroupEntity, ords4NewToOld:Boolean= false, con: Connection): ListBuffer[StockOrderEntity] = {
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var OrderEntLi = new ListBuffer[StockOrderEntity]()
    try {
      val qry = qry4Ords(oigEnty.isBBXDAuto, oigEnty.puar, ords4NewToOld)
      log.debug(" qry4Ords => " + qry)
      pstmt = con.prepareStatement(qry)
      pstmt.setLong(1, oigEnty.projID)
      pstmt.setDate(2, DateUtil.toSqlDate(oigEnty.delDay))
      pstmt.setInt(3, oigEnty.projektartikelId)
      pstmt.setInt(4, oigEnty.dcNr)
      rs = pstmt.executeQuery()
      while (rs.next()) { OrderEntLi.append(stocOrdMapping(rs)) }
    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   getStockOrders() SQL operation is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  getStockOrders() operation is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of try

    OrderEntLi
  } // end of  getStockOrders     

 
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
    
  } //end of setParamtoPstmt   

  def doSave4Rush(artEnt: OMXDArticleEntity, supNo: Option[Int], dcNr: Int, loggedInUserID: String, puarId: Int, isNewDist: Boolean = true,excId:Long,con: Connection,priceCheck:Boolean, ispriceQtyUpd: Boolean = false): Int = {
    var result = 0
    var pstmtHead: PreparedStatement = null
    var pstmtRUSTChild: PreparedStatement = null
    var pstmtRUSUChild: PreparedStatement = null
    var pstmtUpdDist: PreparedStatement = null
    var pstmtDELtoADD: PreparedStatement = null
    var pstmtPRUpd: PreparedStatement = null
    try {
      val addList = artEnt.stores.filter(stEnty => ((stEnty.distQty > 0 || stEnty.distUpdStatus.equalsIgnoreCase(STATUS_ADD)) /*&& stEnty.getChangeType == StateChangeType.ADD*/ ))
      val projVLID = getProjectVlXdId(artEnt.projId, con)

      val ordTyp: String = RUST_TYP //if (filter.get.isRushType) RUST_TYP else BBST_TYP
      var tidLief = artEnt.tid
      var isExcuteHeadIns = false
      var isExcuteDistIns = false
      var isExcuteDistUpd = false
      var isExcuteDELtoADD = false
      var utilGlue: Option[SAUtilGlue] = None
      utilGlue = Some(new SAUtilGlue(con))
      val paxdSupList = utilGlue.get.getPaxdSupplierList()
      paxdSupList.contains(artEnt.suppNo) match {
        case true => {

          addList.foreach(stEnty => { /*changed*/
            addList.isEmpty match {
              case true => log.debug("")
              case false => {
              /*For PAXD supplier we assign store tid_lef instead of aritcle tid*/
                tidLief = stEnty.tid_lief 
                pstmtHead = con.prepareStatement(query4DistHeaderIns)
                /*check the RUSU or BUSU record in the zb_bestellung table ,if not exists then insert the record */
                if (tidLief == -1) {
                  val ordTyp: String = RUSU_TYP //if (filter.get.isRushType) RUSU_TYP else BBSU_TYP
                  tidLief = getExistingTIDPAXD(ordTyp, isNewDist, dcNr, supNo.get, artEnt.projId, projVLID, stEnty.hier_lfd, DateUtil.toSqlDate(artEnt.distOrdDay), DateUtil.toSqlDate(artEnt.distDelDay), con)
                }
                tidLief match {
                  case -1 => {
                    tidLief = getTID4Rush(con)

                    val ordNbr = genRUSHOrderNumber(con)
                    pstmtHead.setLong(1, tidLief)
                    pstmtHead.setLong(2, ordNbr)
                    pstmtHead.setString(3, RUSU_TYP)
                    pstmtHead.setDate(4, DateUtil.toSqlDate(artEnt.distOrdDay))
                    pstmtHead.setDate(5, DateUtil.toSqlDate(artEnt.distDelDay))
                    pstmtHead.setInt(6, supNo.get)
                    pstmtHead.setInt(7, dcNr)
                    pstmtHead.setObject(8, null)
                    pstmtHead.setString(9, STATUS_NEW)
                    pstmtHead.setString(10, null)
                    pstmtHead.setLong(11, artEnt.projId)
                    pstmtHead.setObject(12, null)
                    pstmtHead.setObject(13, stEnty.hier_lfd) /*changed*/
                    pstmtHead.setObject(14, RootApp.vl_HierLfd) /*changed*/
                    pstmtHead.setString(15, FAX_STATUS)
                    pstmtHead.setString(16, loggedInUserID)
                    pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
                    pstmtHead.setString(18, loggedInUserID)
                    pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
                    pstmtHead.setInt(20, puarId)
                    pstmtHead.setInt(21,excId.toInt)
                    pstmtHead.execute()
                   
                  }

                  case _ => /*nothing */
                } // end of match 
                stEnty.tid_lief = tidLief
                /* insert record into child table zb_lief_bestellung for price information */
                isArticleExistInLiefBestellung(tidLief, artEnt.projArtId, con) match {
                  /*If record not existing in zb_lief_bestellung table then insert record with price info */
                  case -1 => {
                    pstmtRUSUChild = con.prepareStatement(query4RUSUChildTab)
                    pstmtRUSUChild.setLong(1, tidLief)
                    pstmtRUSUChild.setLong(2, artEnt.art)
                    pstmtRUSUChild.setLong(3, artEnt.variant)
                    pstmtRUSUChild.setLong(4, artEnt.gebi)
                    pstmtRUSUChild.setInt(5, artEnt.subSysNo)

                    if(priceCheck){
                      pstmtRUSUChild.setObject(6, null)
                    }
                    else{if (artEnt.ufmOrdPrice == 0f) pstmtRUSUChild.setObject(6, null)
                    else pstmtRUSUChild.setFloat(6, artEnt.ufmOrdPrice)
                    }

                    pstmtRUSUChild.setString(7, loggedInUserID)
                    pstmtRUSUChild.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
                    pstmtRUSUChild.setString(9, loggedInUserID)
                    pstmtRUSUChild.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
                    pstmtRUSUChild.setInt(11, artEnt.projArtId)
                    pstmtRUSUChild.execute()
                  }
                  /*If record  existing in zb_lief_bestellung table and Re-added the deleted article  then Update  price info */
                  case _ => {
                        if(!priceCheck){
                        pstmtPRUpd = con.prepareStatement(priceUpdQry)
                        log.debug(" doSave()=> priceUpdQry:" + priceUpdQry)

                        if (artEnt.ufmOrdPrice == 0f) pstmtPRUpd.setObject(1, null) // zb_lief_bestellung.ek_preis_eur
                        else pstmtPRUpd.setFloat(1, artEnt.ufmOrdPrice)
                        pstmtPRUpd.setObject(2, null) // zb_lief_bestellung.ek_preis_eur_letzt
                        /* To set the auditing fields */
                        pstmtPRUpd.setString(3, loggedInUserID)
                        pstmtPRUpd.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
                         pstmtPRUpd.setLong(5, tidLief) // zb_bestellung.tid
                        pstmtPRUpd.setInt(6, artEnt.projArtId) // zb_lief_bestellung.projektartikel_xd_id
                        pstmtPRUpd.execute()
                        }      
                  }
                } // end of recored check match 

              } // end of outer case 
            }
          })
        }

        case false => {
          val addList = artEnt.stores.filter(stEnty => ((stEnty.distQty > 0 || stEnty.distUpdStatus.equalsIgnoreCase(STATUS_ADD)) /* && stEnty.getChangeType == StateChangeType.ADD*/ ))
          addList.isEmpty match {
            case true => log.debug("")
            case false => {
              val ordTyp: String = RUST_TYP 
              val projVLID = getProjectVlXdId(artEnt.projId, con)
              // val projektXdId = artEnt.projId
              var isExcuteHeadIns = false
              var isExcuteDistIns = false
              var isExcuteDistUpd = false
              var isExcuteDELtoADD = false

              tidLief = artEnt.tid
              pstmtHead = con.prepareStatement(query4DistHeaderIns)
              /*check the RUSU record in the zb_bestellung table ,if not exists then insert the record */
              if (tidLief == -1) {
                tidLief = getExistingTID(RUSU_TYP, dcNr, supNo.get, artEnt.projId, projVLID, 0, DateUtil.toSqlDate(artEnt.distOrdDay), DateUtil.toSqlDate(artEnt.distDelDay), con)
              }
              tidLief match {
                case -1 => {
                  tidLief = getTID4Rush(con)
                  val ordNbr = genRUSHOrderNumber(con)
                  pstmtHead.setLong(1, tidLief)
                  pstmtHead.setLong(2, ordNbr)
                  pstmtHead.setString(3, RUSU_TYP)
                  pstmtHead.setDate(4, DateUtil.toSqlDate(artEnt.distOrdDay))
                  pstmtHead.setDate(5, DateUtil.toSqlDate(artEnt.distDelDay))
                  pstmtHead.setInt(6, supNo.get)
                  pstmtHead.setInt(7, dcNr)
                  pstmtHead.setObject(8, null)
                  pstmtHead.setString(9, STATUS_NEW)
                  pstmtHead.setString(10, null)
                  pstmtHead.setLong(11, artEnt.projId)
                  pstmtHead.setObject(12, null)
                  pstmtHead.setObject(13, null)
                  pstmtHead.setObject(14, RootApp.vl_HierLfd)
                  pstmtHead.setString(15, FAX_STATUS)
                  pstmtHead.setString(16, loggedInUserID)
                  pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
                  pstmtHead.setString(18, loggedInUserID)
                  pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
                  pstmtHead.setInt(20, puarId)
                  pstmtHead.setInt(21, excId.toInt)
                  pstmtHead.execute()
                }
                case _ => /*nothing */
              } // end of match 

              /* insert record into child table zb_lief_bestellung for price information */
              isArticleExistInLiefBestellung(tidLief, artEnt.projArtId, con) match {
                /*If record not existing in zb_lief_bestellung table then insert record with price info */
                case -1 => {
                  pstmtRUSUChild = con.prepareStatement(query4RUSUChildTab)
                  pstmtRUSUChild.setLong(1, tidLief)
                  pstmtRUSUChild.setLong(2, artEnt.art)
                  pstmtRUSUChild.setLong(3, artEnt.variant)
                  pstmtRUSUChild.setLong(4, artEnt.gebi)
                  pstmtRUSUChild.setLong(5, artEnt.subSysNo)

                  if(priceCheck){
                    pstmtRUSUChild.setObject(6, null)
                  }
                  else{
                  if (artEnt.ufmOrdPrice == 0f) pstmtRUSUChild.setObject(6, null)
                  else pstmtRUSUChild.setFloat(6, artEnt.ufmOrdPrice)
                  }

                  pstmtRUSUChild.setString(7, loggedInUserID)
                  pstmtRUSUChild.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
                  pstmtRUSUChild.setString(9, loggedInUserID)
                  pstmtRUSUChild.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
                  pstmtRUSUChild.setInt(11, artEnt.projArtId)
                  pstmtRUSUChild.execute()
                }
                /*If record  existing in zb_lief_bestellung table and Re-added the deleted article  then Update  price info */
                case _ => {
                     if(!priceCheck){
                     pstmtPRUpd = con.prepareStatement(priceUpdQry)
                      log.debug(" doSave()=> priceUpdQry:" + priceUpdQry)

                      if (artEnt.ufmOrdPrice == 0f) pstmtPRUpd.setObject(1, null) // zb_lief_bestellung.ek_preis_eur
                      else pstmtPRUpd.setFloat(1, artEnt.ufmOrdPrice)
                      pstmtPRUpd.setObject(2, null) // zb_lief_bestellung.ek_preis_eur_letzt
                      /* To set the auditing fields */
                      pstmtPRUpd.setString(3, loggedInUserID)
                      pstmtPRUpd.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
                      pstmtPRUpd.setLong(5, tidLief) // zb_bestellung.tid
                      pstmtPRUpd.setInt(6, artEnt.projArtId) // zb_lief_bestellung.projektartikel_xd_id
                      pstmtPRUpd.execute() 
                }      
                }
              } // end of recored check match 

            } // end of outer case 
          }
        } // end of ouer match 

      }
      if (pstmtHead != null) pstmtHead.clearParameters()

      /*insert into child  table zb_bkz_verteilung*/
      pstmtRUSTChild = con.prepareStatement(query4RUSTChildTab)
      pstmtDELtoADD = con.prepareStatement(qry4DELtoADDAtArtLevel)
      pstmtUpdDist = con.prepareStatement(qry4UpdatQty)
      log.debug(" query4DistHeaderIns=> " + query4DistHeaderIns)
      log.debug(" ================================== ")
      log.debug(" query4RUSTChildTab=> " + query4RUSTChildTab)
      log.debug(" ================================== ")
      log.debug(" qry4DistUpd=> " + qry4DistUpd)
      addList.foreach(stEle => {
        if (paxdSupList.contains(artEnt.suppNo)) {
          tidLief = stEle.tid_lief
        }
        var tid = getExistingTID(ordTyp, dcNr, supNo.get, 0, projVLID, stEle.hier_lfd.toInt, DateUtil.toSqlDate(artEnt.distOrdDay), DateUtil.toSqlDate(artEnt.distDelDay), con)
        var soNr = 0l
        isNewDist match {
          /*get the existing sales order number for the store (store hier_lfd ) and for the same delday*/
          case false => soNr = getExistingSoNr(stEle.hier_lfd, projVLID, dcNr, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), ordTyp, con)
          case _     => /*Nothing to do */
        } // end of match 

        tid match {
          case -1 => {
            tid = getTID4Rush(con);
            pstmtHead.setLong(1, tid)
            pstmtHead.setObject(2, null)
            pstmtHead.setString(3, ordTyp)
            pstmtHead.setDate(4, DateUtil.toSqlDate(artEnt.distOrdDay))
            pstmtHead.setDate(5, DateUtil.toSqlDate(artEnt.distDelDay))
            pstmtHead.setObject(6, null)
            pstmtHead.setInt(7, dcNr)
            pstmtHead.setString(8, STATUS_INITIAL)
            pstmtHead.setObject(9, null)
            pstmtHead.setObject(10, null)
            pstmtHead.setObject(11, null)
            pstmtHead.setInt(12, projVLID)
            pstmtHead.setInt(13, stEle.hier_lfd)
            pstmtHead.setObject(14, RootApp.vl_HierLfd)
            pstmtHead.setObject(15, FAX_STATUS)
            pstmtHead.setString(16, loggedInUserID)
            pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtHead.setString(18, loggedInUserID)
            pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtHead.setInt(20, puarId)
            pstmtHead.setObject(21, null)
            pstmtHead.addBatch()
            isExcuteHeadIns = true
          }
          case _ => /*nothing */
        } // end of match 

        isNewStoreRecExistInDist(tid, tidLief, artEnt.projArtId,excId.toInt, con) match {

          case true => {
            //pstmtUpdDist.clearParameters()
            pstmtUpdDist.setString(1, null) //status 

            /* Updating the order qty and price */
            pstmtUpdDist.setFloat(2, stEle.distQty1) // akt_menge_1
            pstmtUpdDist.setFloat(3, stEle.distQty2) // akt_menge_2
            pstmtUpdDist.setFloat(4, stEle.distQty3) // akt_menge_3
            pstmtUpdDist.setFloat(5, stEle.distQty4) // akt_menge_4
            pstmtUpdDist.setObject(6, null) // letzte_ges_menge
            pstmtUpdDist.setLong(7, 0l) // markt_bestell_nr_1
            pstmtUpdDist.setString(8, STATUS_NEW)

            /* To set the auditing fields */
            pstmtUpdDist.setString(9, loggedInUserID)
            pstmtUpdDist.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*where clauss*/
            pstmtUpdDist.setLong(11, tid) // tid
            pstmtUpdDist.setLong(12, tidLief) // tid_lief
            pstmtUpdDist.setInt(13, artEnt.projArtId) // projektartikel_xd_id
            pstmtUpdDist.addBatch()
            isExcuteDistUpd = true

          }
          case _ => {

            pstmtRUSTChild.setLong(1, tid)
            pstmtRUSTChild.setLong(2, tidLief)
            pstmtRUSTChild.setInt(3, artEnt.art)
            pstmtRUSTChild.setInt(4, artEnt.variant)
            pstmtRUSTChild.setInt(5, artEnt.gebi)
            pstmtRUSTChild.setInt(6, artEnt.subSysNo)
            pstmtRUSTChild.setFloat(7, stEle.distQty1)
            pstmtRUSTChild.setFloat(8, stEle.distQty2)
            pstmtRUSTChild.setFloat(9, stEle.distQty3)
            pstmtRUSTChild.setFloat(10, stEle.distQty4)

            if (stEle.distQty > 0f) pstmtRUSTChild.setLong(11, soNr) // MARKT_BESTELL_NR_1
            else pstmtRUSTChild.setLong(11, 0) // MARKT_BESTELL_NR_1
            pstmtRUSTChild.setLong(12, 0) // MARKT_BESTELL_NR_2
            pstmtRUSTChild.setLong(13, 0) // MARKT_BESTELL_NR_3
            pstmtRUSTChild.setLong(14, 0) // MARKT_BESTELL_NR_4

            pstmtRUSTChild.setFloat(15, artEnt.dcMoq)
            pstmtRUSTChild.setInt(16, if (artEnt.dcOrdFactor) 1 else 0)

            isNewDist match {
              case true => {
                pstmtRUSTChild.setObject(17, null) // zb_bkz_verteilung.status
                pstmtRUSTChild.setString(18, STATUS_NEW) // zb_bkz_verteilung.STATUS_EXPORT_STORE
                pstmtRUSTChild.setString(19, STATUS_NEW) //zb_bkz_verteilung.STATUS_EXPORT_MDLS

              } // end of case true
              case _ => {
                (artEnt.isAddedArticle || artEnt.is1StAddArtcile) match {
                  case true => {
                    /*in case of ADD Article  and RE-Add deleted article */
                    pstmtRUSTChild.setString(17, STATUS_ADD) // zb_bkz_verteilung.status
                    pstmtRUSTChild.setString(18, STATUS_EXP) // zb_bkz_verteilung.STATUS_EXPORT_STORE
                    pstmtRUSTChild.setString(19, STATUS_EPR) //zb_bkz_verteilung.STATUS_EXPORT_MDLS

                  }
                  case _ => {
                    /*i ncase of  EXP */
                    if (ispriceQtyUpd) pstmtRUSTChild.setString(17, STATUS_PR_QU_UPD)
                    else pstmtRUSTChild.setString(17, STATUS_QU_UPD)
                    pstmtRUSTChild.setString(18, STATUS_EXP) // zb_bkz_verteilung.STATUS_EXPORT_STORE
                    pstmtRUSTChild.setString(19, artEnt.distOrdStatus) //zb_bkz_verteilung.STATUS_EXPORT_MDLS

                  }
                } // end of  artEnt.isAddedArticle match  
              } // end of case _

            } // end of    filter.get.isNewDist match   

            pstmtRUSTChild.setString(20, loggedInUserID)
            pstmtRUSTChild.setTimestamp(21, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtRUSTChild.setString(22, loggedInUserID)
            pstmtRUSTChild.setTimestamp(23, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtRUSTChild.setInt(24, artEnt.projArtId)
            pstmtRUSTChild.addBatch()
            isExcuteDistIns = true
          }
        }

      }) // end of store loop 

      /*executing the batch */
      if (isExcuteHeadIns) pstmtHead.executeBatch()
      if (isExcuteDistIns) pstmtRUSTChild.executeBatch()
      if (isExcuteDistUpd) pstmtUpdDist.executeBatch()

      /*In case of  Re-adding the deletd article ,If  user has come with store level filter criteria then others store has to be set to "ADD" status  */
      if (isExcuteDELtoADD) pstmtDELtoADD.execute()
      log.debug(" OMXDCUDGlue() doSave => article Add/upd  successfully done .. for artNr[ " + artEnt.art + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("OMXDCUDGlue() => doSave ) SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  doSave() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      if (pstmtHead != null) pstmtHead.close(); if (pstmtRUSTChild != null) pstmtRUSTChild.close()
      if (pstmtRUSUChild != null) pstmtRUSUChild.close(); if (pstmtUpdDist != null) pstmtUpdDist.close()
      if (pstmtDELtoADD != null) pstmtDELtoADD.close(); if (pstmtPRUpd != null) pstmtPRUpd.close()
    }
    result
  } // end of doSave 
  
  
   def getExistingTIDPAXD(bestllTyp: String,isNewDist:Boolean=true,dcNr:Int,supNo: Int,projektXdId: Long, projVLID: Int, stHierLfd: Int, ordDate: Date, deliveryDate: Date, con: Connection): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    var finalQuery = ""
    try {
      
      if (bestllTyp == RUSU_TYP) {
        finalQuery = sqlToFetchExistingTID + checkProjektXdId(projektXdId)
       if(isNewDist)
       {   
              finalQuery = finalQuery + " " + checkOrdStatus(STATUS_NEW, STATUS_NOTIFIED)   
       }
        finalQuery = finalQuery + " " + checkSupplier(supNo)
        finalQuery = finalQuery + " " + checkHierLfd(stHierLfd)
      }
      pstmt = con.prepareStatement(finalQuery)
      pstmt.setString(1, bestllTyp)
      pstmt.setDate(2, DateUtil.toSqlDate(ordDate)) // distribution order day
      pstmt.setDate(3, DateUtil.toSqlDate(deliveryDate)) // distribution delivery day 
      pstmt.setInt(4, dcNr)
      
      
      log.debug(" final query=> " + finalQuery)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("tid")
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    }
    result
  }


   /* To get the sales line id by giving project ID */
  def getProjectVlXdId(projXdId: Long, con: Connection): Int = {
    var result: Int = -1
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(sqlToFetchProjVlXdId4Rush)
      log.debug(" sqlToFetchProjVlXdId=> " + sqlToFetchProjVlXdId4Rush)
      pstmt.setLong(1, projXdId)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("PROJEKT_VL_XD_ID")
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error(" OMXDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getProjectVlXdId  

  
  /* get the existing sales order no  for the store and same delday*/
  def getExistingSoNr(stHierLfd: Int, projVLId: Int, dcNo: Int, delDay: Date, distDay: Date, ordTyp: String, con: Connection): Long = {
    var result: Long = 0l
    var pstmt: PreparedStatement = null
    try {
      log.debug(" qryToFetchExistingSONr=> " + qryToFetchExistingSONr)
      pstmt = con.prepareStatement(qryToFetchExistingSONr)

      pstmt.setDate(1, DateUtil.toSqlDate(delDay))
      pstmt.setDate(2, DateUtil.toSqlDate(distDay))
      pstmt.setInt(3, stHierLfd)
      pstmt.setInt(4, dcNo)
      pstmt.setString(5, ordTyp)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("salesOrdNo")
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingSoNr () Getting salesOrdNo failed :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingSoNr ()  Getting salesOrdNo failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getExistingSONr   

  
    /* To check store dist record  exist in zb_bkz_verteilung. returns true if exist otherwise false */
  def isStoreRecExistInDist(tid: Long, tidLief: Long, projArtId: Int, con: Connection): Boolean = {
    var result: Boolean = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" isStoreRecExistInDist()=>  qry4StoreExistInDist=> " + qry4StoreExistInDist)
      pstmt = con.prepareStatement(qry4StoreExistInDist)
      pstmt.setLong(1, tid)
      pstmt.setLong(2, tidLief)
      pstmt.setInt(3, projArtId)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        if (rs.getInt("cnt") != 0) result = true
      }
      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => isStoreRecExistInDist ()    failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  isStoreRecExistInDist ()   failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } // end of isStoreRecExistInDist  

  
  def isNewStoreRecExistInDist(tid: Long, tidLief: Long, projArtId: Int, execId:Int,con: Connection): Boolean = {
   var result: Boolean = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" isStoreRecExistInDist()=>  qry4StoreExistInDist=> " + qry4NewStoreExistInDist)
      pstmt = con.prepareStatement(qry4NewStoreExistInDist)
      pstmt.setLong(1, tid)
      pstmt.setLong(2, tidLief)
      pstmt.setInt(3, projArtId)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        if (rs.getInt("cnt") != 0) result = true
      }
      if (rs != null) rs.close()      
        updateExecId4ExsisitingOrd(tidLief, execId, con)
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => isStoreRecExistInDist ()    failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  isStoreRecExistInDist ()   failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } // end of isStoreRecExistInDist
  
  /**
   * This method update execId for exisisting Order
   */
  def updateExecId4ExsisitingOrd(tid:Long,execId:Int,con:Connection):Int={
    var rs: Int = 0 
    var pstmt:PreparedStatement=null
    try{
      pstmt=con.prepareStatement(updateExecId)
      pstmt.setInt(1,execId)
      pstmt.setLong(2,tid)
      rs=pstmt.executeUpdate() 
    }catch {
      case e: Exception => {
        log.error("error in updateExecId4ExsisitingOrd"+tid+"for "+execId,e)
      }
    } finally {
      if(pstmt!=null)pstmt.close()    
    }
    rs   
  }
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
 
  /* To check article is exist in zb_lief_bestellung. returns true if exist otherwise false */
  def isArticleExistInLiefBestellung(tid: Long, projArtXdId: Int, con: Connection): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug(" sqlToFetchExistingTID=> " + sqlToChkExistArt)
      pstmt = con.prepareStatement(sqlToChkExistArt)
      pstmt.setLong(1, tid)
      pstmt.setInt(2, projArtXdId)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong(1)
      }
      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } // end of isArticleExistInLiefBestellung

def checkProjektVL(proVlId: Int) = "and zb.projekt_vl_xd_id   = " + proVlId
  def checkHierLfd(storeHierLfd: Int) = "and zb.hier_lfd   = " + storeHierLfd
  def checkSupplier(supplier: Int) = "and zb.lief_nr   = " + supplier
  def checkOrdStatus(ordStatusNew: String, notified: String) = "and (zb.bestell_status  =" + "'" + ordStatusNew + "'" + " or zb.bestell_status = " + "'" + notified + "')"
  def checkOrdStatusRushnotNew(ordStatusNew: String, notified: String,export:String) = "and (zb.bestell_status  =" + "'" + ordStatusNew + "'" +" or zb.bestell_status = " + "'"+export+"'"+" or zb.bestell_status = " + "'" + notified + "')"
  def checkProjektXdId(projektXdId: Long) = "and zb.projekt_xd_id   = " + projektXdId

   def getExistingTID(bestllTyp: String,dcNr:Int,supNo:Int,projektXdId: Long, projVLID: Int, stHierLfd: Int, ordDate: Date, deliveryDate: Date, con: Connection, suppNo: Int = 0): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    var finalQuery = ""
    try {
      if (bestllTyp == RUSU_TYP) {
        finalQuery = sqlToFetchExistingTID + checkProjektXdId(projektXdId)
        finalQuery = finalQuery + " " + checkSupplier(supNo)
        finalQuery = finalQuery + " " + checkOrdStatus(STATUS_NEW, STATUS_NOTIFIED)
      }
      
      if (bestllTyp == RUST_TYP) {
        finalQuery = sqlToFetchExistingTID + checkProjektVL(projVLID)
        finalQuery = finalQuery + " " + checkHierLfd(stHierLfd)
      }

      pstmt = con.prepareStatement(finalQuery)
      pstmt.setString(1, bestllTyp)
      pstmt.setDate(2, DateUtil.toSqlDate(ordDate)) // distribution order day
      pstmt.setDate(3, DateUtil.toSqlDate(deliveryDate)) // distribution delivery day
      pstmt.setInt(4, dcNr)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("tid")
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    }
    result
  }
//promo query
  val artPromoInfo = """
                        select 
                    ass.werbe_info as promotion

            from ZB_PROJEKTARTIKEL_XD ass 
            where  1=1
            and rownum  = 1 
            and ass.art_nr  = ?
            and ass.var     = ?
            and ass.gebi_nr = ?
                  and trunc(?) BETWEEN ass.gueltig_ab AND ass.gueltig_bis
 
   """

   
   val StoreQry="""select HIER_LFD from zb_bestellung where bestell_nr= ?"""
 val getStoreIDQry = """select distinct bkz, bname from zb_rt_bkz2_view where hier_lfd = ? and rownum =1"""
  
    /*
  * Missing article info from zb_artikel_view table  
  */
  val artInfoQry = """
                        select 
              art.art_bez as artDesc 
             ,art.gebi content_bundle 
             ,art.sg_nummer  sgNr
            ,ZB150K01.getSubsysNr(art.art_nr, art.var, art.gebi_nr, sysdate,?)  subsys
                  ,art.sorten_text sorttext
                  ,art.groessen_text sizetext
            from zb_artikel_view  art 
            where  1=1
            and rownum  = 1 
            and art_nr  = ?
            and var     = ?
            and gebi_nr = ?
              and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
                  and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
                  and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
    
            """

  

  /* SQL to get the  zb_bestellung TID, for type STAS */
  var sqlToGetDistributionTid = """
select zb.tid                                                                             
 from zb_bestellung zb                                                                     
 where zb.bestell_typ = ?                                                             
 and zb.bestell_dat = ?                                                          
 and zb.liefer_dat = ?
 and zb.projekt_vl_xd_id = ?                                                         
 and zb.lager_lief_nr = ?                                                              
 and zb.hier_lfd = ?
"""
   /**
   * Query to insert a new PRED order record in zb_bestellung.
   */
  def getInsertPredQuery(parent: StockAssignArticleEntity): String = {
    var insertPredQuery = """
insert into zb_bestellung(tid,                                                               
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
          LETZ_AEND_DAT,
      PROJEKT_XD_ID
) values(?          --  Tid                                                                                 
        ,null       --  BESTELL_NR                                                         
        ,'PRED'     --  BESTELL_TYP                                                         
        ,?          --  BESTELL_DAT  1                                                      
        ,?          --  LIEFER_DAT   2                                                       
        ,?          --  ERSTE_ZWEITE_LIEF_KZ  3                                              
        ,null       --  LIEF_NR   (null)                                                     
        ,?          --  LAGER_LIEF_NR    4                                                  
        ,'INITIAL'  --  STATUS                                                             
        ,null       --  BESTELL_STATUS                                                     
        ,null       --  BESTELL_ART                                                         
        ,?          --  EKSG_XD_ID   5                                                                                                                 
        ,?          --  PROJEKT_VL_XD_ID  6                                                  
        ,?          --  HIER_LFD    (store id) 7                                             
        ,?          --  HIER_LFD_VL     8                                                   
        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
        ,null       --  LIEFER_DAT_NAECHST                                                 
        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
        ,null       --  FAX_STATUS                                                         
        ,null       --  KOMMENTAR                                                          
        ,?          --  ERST_PERS_NR  9                                                        
        ,?          --  ERST_DAT      10                                                       
        ,?          --  AEND_PERS_NR  11                                                       
        ,?          --  LETZ_AEND_DAT 12 
    ,?)     --  PROJEKT_XD_ID 13 
"""
    insertPredQuery
  } //end of getInsertSTASQuery

  
  
  /* Query to get the TID of ZB_T_TEMP_PARAMETER table*/
  var newTIDQuery = "SELECT TID_SEQ.NEXTVAL as req_seq FROM dual"






   /* Query to get NEW/EPR/EXP distributions  */
  val qry4XDockArticles = """
                   select
                                    distinct
                                     zlb.art_nr                 as artNo
                                    ,zlb.var                    as varNo
                                    ,zlb.gebi_nr                as gebiNo
                                    ,zlb.subsys_art_nr          as subSysNo
                                   
                                    ,zbv.miab_menge             as dcMoq
                                    ,zbv.vielfach_kz            as dcOrdFactor                                    
                                    ,zlb.ek_preis_eur           as ufmPrice
                                    ,stoc.bestell_nr             as ordNo

                                    ,stoc.LAGER_LIEF_NR         as dcNo
                                    ,stoc.bestell_status       as ordStatus 
                          
                                    ,nvl(zbv.status_export_mdls,' ')     as distOrdStatus
                                    ,nvl(zbv.status,' ')        as distUpdStatus
                                    ,stoc.bestell_dat           as stocOrdDay 
                                    ,stoc.liefer_dat            as stocDelDay                                     
                                    ,dist.liefer_dat            as distDelDay 
                                    ,dist.bestell_dat           as distOrdDay    
                                    ,stoc.lief_nr               as suppNo
                                    , 'supp'              as suppName

                                    ,akt_menge_1                as akt_menge_1
                                    ,akt_menge_2                as akt_menge_2    
                                    ,akt_menge_3                as akt_menge_3
                                    ,akt_menge_4                as akt_menge_4
                              
                                    ,zbv.projektartikel_xd_id   as projArtId
                                    ,zbv.markt_bestell_nr_1     as salesOrdNr1

                                    ,dist.hier_lfd              as stHiefLfd                                    
                                    ,zbv.tid                    as tid
                                    ,zbv.tid_lief               as tid_lief
                                    ,( akt_menge_1 +akt_menge_2+akt_menge_3+akt_menge_4)  as orgAssQty
                                     , zbv.export_nummer       as expNr
                       ,stoc.projekt_xd_id       as projId
                    ,trim(stoc.status)       as ordType
                    ,stoc.liefer_dat_letzt     as oldStocDelDay
                            from  zb_bestellung stoc
                            ,zb_bestellung dist 
                            ,zb_lief_bestellung zlb
                            ,zb_bkz_verteilung zbv
                           -- ,li_lieferant ll 
                            where  1=1 
                            and stoc.tid                 = zlb.tid
                            and dist.tid                 = zbv.tid 
                         --   and stoc.lief_nr             = ll.lief_nr
                            and stoc.tid                 = zbv.tid_lief               
                and zlb.projektartikel_xd_id = zbv.projektartikel_xd_id                           
    
            """
                                  
 val suppNameQry = """    
              select  li.match_name as suppName 
              from li_allg liallg , li_lieferant li 
              where 1=1 
              and trunc(sysdate) between trunc(liallg.gueltig_ab) and trunc(liallg.gueltig_bis)
              and li.lief_nr = liallg.lief_nr 
              and li.lief_nr = ?  
                """
  
  
  
  
  def getTempArtVarGebiSuppQuery(): String = {
    val result = """
          insert  all into  zb_temp_artvargebi_supp 
        select 
         ma.art_nr
        ,ma.var 
        ,ma.gebi_nr 
        ,ma.lief_nr
        ,ma.sperr_stat
        ,ma.hier_lfd 
        ,ma.gueltig_ab
        ,ma.gueltig_bis
         from ma_hier_var_gebi_lief_dat ma
              ,zb_temp_artvargebi zta
        where   1               = 1  
          AND  ma.art_nr       = zta.art_nr 
        AND ma.var           = zta.var 
        AND ma.gebi_nr       = zta.gebi_nr 
            AND (  ma.hier_lfd =0 OR  ma.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE  zv.kz_aktiv =1  ) ) 
          AND ma.sperr_stat   =0
                AND  not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
                AND  not exists  (SELECT ats.wert_von  from am_t_steuerung ats  
                                  where to_number(wert_von) = ma.lief_nr
                                    and  upper(dg_name) like '%MDL%'
                                 )
          """
    result
  } //end of getTempArtVarGebiSuppQuery    
  
  
  def getTempAVGSuppQryWhereClause(suppNo: Int) = {
    if (suppNo != 0) "  and to_number(ma.LIEF_NR) in (" + suppNo + ") " else ""
  }
  
  
  
   def getArtSuppQryHead(): String = {
    val result =
      """
      SELECT   distinct
      lief.art_nr             AS artNr
      ,lief.var               AS varNr 
      ,lief.gebi_nr           AS gebiNr
      ,li.lief_nr             AS suppNr 
      ,upper(li.match_name)   AS suppName
      FROM li_lieferant li,  
      li_allg liallg,  
      ma_var_gebi_lief lief,  
      ma_gebinde gebi,
      zb_temp_artvargebi_supp  sperr,  
      zb_temp_artvargebi  zta
      WHERE 1               = 1   
      AND   gebi.art_nr        = lief.art_nr 
      AND gebi.gebi_nr       = lief.gebi_nr 
      AND gebi.kz_ek         = 1 
      
      AND lief.lief_nr       = liallg.lief_nr 
      AND lief.lief_nr       = li.lief_nr 
      AND liallg.loesch_kz   = 0 
      
      AND lief.art_nr        = sperr.art_nr 
      AND lief.var           = sperr.var 
      AND lief.gebi_nr       = sperr.gebi_nr 
      AND lief.lief_nr       = sperr.lief_nr 
  
      AND lief.art_nr        = zta.art_nr 
      AND lief.var           = zta.var 
      AND lief.gebi_nr       = zta.gebi_nr
        AND liallg.lief_art not in('I','L')
      
      AND not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = li.lief_nr)
      AND sperr.sperr_stat   =0
    """
    result
  } //end of getArtDCSuppQryHead

   
    
 def getSuppFilterClauss = """  AND  trunc(?)  BETWEEN trunc(liallg.gueltig_ab) AND trunc(liallg.gueltig_bis)
                and to_number(lief.LIEF_NR) = ?
                AND  trunc(?)  BETWEEN trunc(sperr.gueltig_ab) AND trunc(sperr.gueltig_bis)
            """
  


 /*query to fetch the existing sales order number for the store and delday */
  val qryToFetchExistingSONr = """ 
              select  
              max(markt_bestell_nr_1)  as salesOrdNo
              from  
               zb_bestellung dist 
              ,zb_bkz_verteilung zbv
              where 1             = 1 
              and dist.tid                = zbv.tid 
              and trunc(dist.liefer_dat)  = ?
                and trunc(dist.bestell_dat) = ?
                and dist.hier_lfd           = ?
                and dist.lager_lief_nr      = ? 
              and  bestell_typ        = ?

"""

/*query to check store record exists in distribution table*/
  val qry4StoreExistInDist = """
      select count(*) as cnt
      from  zb_bkz_verteilung zbv
    where 1=1 
    and   zbv.tid               = ?
    and   zbv.tid_lief          = ?
      and   zbv.projektartikel_xd_id    = ?
       AND ZBV.STATUS_EXPORT_MDLS='EPR'
      and zbv.status_export_store='EXP'
    """
 val qry4NewStoreExistInDist = """
      select count(*) as cnt
      from  zb_bkz_verteilung zbv
    where 1=1 
    and   zbv.tid               = ?
    and   zbv.tid_lief          = ?
      and   zbv.projektartikel_xd_id    = ?
       AND ZBV.STATUS_EXPORT_MDLS='NEW'
      and zbv.status_export_store='NEW'
    """

   
  
  
  
  /* query to get RUSH order additional information */
  val rushOrdAddtnalInfo = """
             select c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 ) MD_PLUS from dual 
      """
 /*Query to get new RUSH order number */
  val rushOrderQuery = """
             SELECT HBJ_SEQ02.nextval FROM dual
      """
 /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToChkExistArt = """
      select tid as tid 
      from  zb_lief_bestellung zb
    where 1=1 
    and   zb.tid   = ?
    and   zb.projektartikel_xd_id   = ?
    """

    /*Query to update  the price for the BBXD/RUSH order in zb_lief_bestellung.ek_preis_eur   */
  val priceUpdQry = """ 
            update zb_lief_bestellung zlb 
                   set zlb.ek_preis_eur        = ?
                    ,zlb.ek_preis_eur_letzt  = ?
                                  ,zlb.aend_pers_nr        = ?
                                  ,zlb.letz_aend_dat       = ?
  
            where 1                         = 1 
            and  zlb.tid                    = ?
            and  zlb.projektartikel_xd_id   = ?
"""
  /*In case of  Re-adding the deletd article ,If  user has come with store level filter criteria then others store has to be set to "ADD" status  */
  val qry4DELtoADDAtArtLevel = """ 
            update    zb_bkz_verteilung zbv 
                         set zbv.status        = '"""+STATUS_ADD+"""'
                        ,status_export_mdls    = '"""+STATUS_EPR+"""'                   
                        ,zbv.letzte_ges_menge  = decode ( zbv.status ,'"""+STATUS_DEL+"""',null,zbv.letzte_ges_menge )
                              ,zbv.aend_pers_nr = ?
                              ,zbv.letz_aend_dat = ?
                        
            where 1                   = 1 
            and zbv.tid_lief          =  ?
              and zbv.projektartikel_xd_id    = ?
                  
    """
       /**
   * Query to insert a new RUSH record into ZB_LIEF_BESTELLUNG.
   */
  val query4RUSUChildTab = """
            insert into ZB_LIEF_BESTELLUNG 
                        ( 
                        TID    
                        ,ART_NR                         
                        ,VAR                            
                        ,GEBI_NR
                            ,SUBSYS_ART_NR
                                                ,EK_PREIS_EUR
                                                ,ERST_PERS_NR
                        ,ERST_DAT                       
                        ,AEND_PERS_NR                   
                        ,LETZ_AEND_DAT                  
                        ,PROJEKTARTIKEL_XD_ID
                        ) 
                    values (
                            ?            ----TID                       
                           ,?             ----ART_NR                         
                           ,?             ----VAR                            
                           ,?             ----GEBI_NR
                             ,?             ----SUBSYS_ART_NR
                             ,?             ----EK_PREIS_EUR
                           ,?             ----ERST_PERS_NR                   
                           ,?             ----ERST_DAT                       
                           ,?             ----AEND_PERS_NR                   
                           ,?             ----LETZ_AEND_DAT                  
                           ,?             ----PROJEKTARTIKEL_XD_ID                         
                        )
      """
   /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToFetchExistingTID = """
      select tid 
      from  zb_bestellung zb
    where 1=1 
    and   zb.bestell_typ   = ?
    and trunc(zb.bestell_dat) = trunc(?)
    and trunc(zb.liefer_dat)  = trunc(?)
    and zb.lager_lief_nr      = ?
    
    """

  val qry4UpdatQty="""
    
    
      update    zb_bkz_verteilung zbv 
                         set zbv.status        = ?
                              ,zbv.akt_menge_1     = ?
                              ,zbv.akt_menge_2     = ?
                              ,zbv.akt_menge_3     = ?
                              ,zbv.akt_menge_4     = ?
                        ,zbv.letzte_ges_menge = ?
                        ,zbv.markt_bestell_nr_1= ?
                        ,zbv.status_export_mdls = ?
                              ,zbv.aend_pers_nr = ?
                              ,zbv.letz_aend_dat = ?
            where 1              = 1 
            and zbv.tid          =  ?
            and zbv.tid_lief     =  ?
              and zbv.projektartikel_xd_id    = ?
             --   and zbv.markt_bestell_nr_1      = ? 
          
    """

  val qry4DistUpd = """ 
            update    zb_bkz_verteilung zbv 
                         set zbv.status        = ?
                        ,status_export_mdls    = ?                    
                        ,status_export_store   = ?
                              ,zbv.akt_menge_1     = ?
                              ,zbv.akt_menge_2     = ?
                              ,zbv.akt_menge_3     = ?
                              ,zbv.akt_menge_4     = ?
                        ,markt_bestell_nr_1    = ?
                        ,zbv.letzte_ges_menge  = decode ( zbv.status ,'""" + STATUS_DEL + """',null,zbv.letzte_ges_menge )
                              ,zbv.aend_pers_nr = ?
                              ,zbv.letz_aend_dat = ?
                        
            where 1              = 1 
            and zbv.tid          =  ?
            and zbv.tid_lief     =  ?
              and zbv.projektartikel_xd_id    = ?
    """
    /* Query to get the TID of ZB_BESTELLUNG table*/
  val query4TID = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"

   val query4DistHeaderIns = """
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
                      LETZ_AEND_DAT ,
                    EKSG_XD_ID ,
                    MARKT_BESTELL_XD_ID
                  ) values(
                   ?          --  TID          1
                    ,?      --  BESTELL_NR   2                                                        
                    ,?     --  BESTELL_TYP        3                                                 
                    ,TRUNC(?)            --  BESTELL_DAT 4                                                       
                    ,?             --  LIEFER_DAT   5                                                       
                    ,1           --  ERSTE_ZWEITE_LIEF_KZ                                               
                    ,?          --  LIEF_NR    6                                                     
                    ,?             --  LAGER_LIEF_NR    7                                                  
                    ,?            --  STATUS     8                                                        
                    ,?          --  BESTELL_STATUS  9                                                   
                    ,?          --  BESTELL_ART   10
                  ,?          --  PROJEKT_XD_ID    11                                                     
                    ,?          --  PROJEKT_VL_XD_ID 12                                                       
                    ,?          --  HIER_LFD    (store id)   13                                           
                    ,?     --  HIER_LFD_VL     14                                                   
                    ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
                    ,null       --  LIEFER_DAT_NAECHST                                                 
                    ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
                    ,?       --  FAX_STATUS           15                                              
                   ,null       --  KOMMENTAR                                                                                                                    
                    ,?          --  ERST_PERS_NR  16                                                      
                    ,?          --  ERST_DAT      17                                                       
                    ,?          --  AEND_PERS_NR  18                                                       
                    ,?          --  LETZ_AEND_DAT 19
                    ,?          ----  EKSG_XD_ID   20
                    ,?        ---   MARKT_BESTELL_XD_ID 21
                  )         
    
                        """
                        
  
  
  
   /**
   * Query to insert a new RUSH record into ZB_BKZ_VERTEILUNG.
   */
  val query4RUSTChildTab = """
            insert into ZB_BKZ_VERTEILUNG 
                        ( 
                        TID                            
                        ,TID_LIEF                       
                        ,ART_NR                         
                        ,VAR                            
                        ,GEBI_NR                        
                        ,SUBSYS_ART_NR                  
                        ,SOLL_MENGE_1                   
                        ,SOLL_MENGE_2                   
                        ,SOLL_MENGE_3                   
                        ,SOLL_MENGE_4                   
                        ,AKT_MENGE_1                    
                        ,AKT_MENGE_2                    
                        ,AKT_MENGE_3                    
                        ,AKT_MENGE_4                    
                        ,LETZTE_GES_MENGE               
                        ,MARKT_BESTELL_POS_1            
                        ,MARKT_BESTELL_POS_2            
                        ,MARKT_BESTELL_POS_3            
                        ,MARKT_BESTELL_POS_4            
                        ,MARKT_BESTELL_NR_1             
                        ,MARKT_BESTELL_NR_2             
                        ,MARKT_BESTELL_NR_3             
                        ,MARKT_BESTELL_NR_4             
                        ,MIAB_MENGE                     
                        ,VIELFACH_KZ                    
                        ,GESPERRT                       
                        ,VERTEIL_KZ                     
                        ,STATUS                         
                        ,EXPORT_NUMMER                  
                        ,STATUS_EXPORT_STORE            
                        ,STATUS_EXPORT_MDLS             
                        ,ERST_PERS_NR                   
                        ,ERST_DAT                       
                        ,AEND_PERS_NR                   
                        ,LETZ_AEND_DAT                  
                        ,PROJEKTARTIKEL_XD_ID           
                        ,BESTELLUNG_ZUGEORDNET                       
                        ) 
                    values (
                            ?            ----TID    1                        
                           ,?             ----TID_LIEF   2                    
                           ,?             ----ART_NR     3                    
                           ,?             ----VAR       4                     
                           ,?             ----GEBI_NR    5                    
                           ,?             ----SUBSYS_ART_NR   6               
                           ,0            ----SOLL_MENGE_1                   
                           ,0             ----SOLL_MENGE_2                   
                           ,0             ----SOLL_MENGE_3                   
                           ,0             ----SOLL_MENGE_4                   
                           ,?              ----AKT_MENGE_1                    
                           ,?             ----AKT_MENGE_2                    
                           ,?             ----AKT_MENGE_3                    
                           ,?             ----AKT_MENGE_4   10                 
                           ,null          ----LETZTE_GES_MENGE               
                           ,0             ----MARKT_BESTELL_POS_1            
                           ,0             ----MARKT_BESTELL_POS_2            
                           ,0             ----MARKT_BESTELL_POS_3            
                           ,0             ----MARKT_BESTELL_POS_4            
                           ,?             ----MARKT_BESTELL_NR_1             
                           ,?             ----MARKT_BESTELL_NR_2             
                           ,?             ----MARKT_BESTELL_NR_3             
                           ,?             ----MARKT_BESTELL_NR_4             
                           ,?             ----MIAB_MENGE    11                 
                           ,?             ----VIELFACH_KZ    12                
                           ,0             ----GESPERRT                       
                           ,0             ----VERTEIL_KZ                     
                           ,?             ----STATUS                         
                           ,1             ----EXPORT_NUMMER  13                
                           ,?             ----STATUS_EXPORT_STORE  14          
                           ,?             ----STATUS_EXPORT_MDLS     15        
                           ,?             ----ERST_PERS_NR            16       
                           ,?             ----ERST_DAT                17       
                           ,?             ----AEND_PERS_NR            18       
                           ,?             ----LETZ_AEND_DAT            19      
                           ,?             ----PROJEKTARTIKEL_XD_ID  20
                           ,0             ----BESTELLUNG_ZUGEORDNET                           
                        )
      """
  
  
  
    /**
   * To get the article query related to the given filter criteria.
   */
  def getArticleFilterQuery(filterEnty: StockAssignSelectedEntity, oige: (OIGroupEntity, ListBuffer[OIEntity])): String = {
    var resultQuery = ""
    if (filterEnty != null) {
      resultQuery = (getArtDCStQueryForAnArticle(filterEnty, oige) + filterEnty.getParamWhereClause() + artDCStFilterQueryTail)
    }

    resultQuery
  } //end of getArticleFilterQuery
/* Query to get the insert statement for stock distribution record */
  def getInsertDistributeQuery() = {
    var insertDistQuery = """
INSERT INTO ZB_BKZ_VERTEILUNG (
     TID                                     
    ,TID_LIEF                                
    ,ART_NR                                  
    ,VAR                                     
    ,GEBI_NR                                 
    ,SUBSYS_ART_NR                           
    ,SOLL_MENGE_1                            
    ,SOLL_MENGE_2                            
    ,SOLL_MENGE_3                            
    ,SOLL_MENGE_4                            
    ,AKT_MENGE_1                             
    ,AKT_MENGE_2                             
    ,AKT_MENGE_3                             
    ,AKT_MENGE_4                             
    ,LETZTE_GES_MENGE                        
    ,MARKT_BESTELL_POS_1                     
    ,MARKT_BESTELL_POS_2                     
    ,MARKT_BESTELL_POS_3                     
    ,MARKT_BESTELL_POS_4                     
    ,MARKT_BESTELL_NR_1                      
    ,MARKT_BESTELL_NR_2                      
    ,MARKT_BESTELL_NR_3                      
    ,MARKT_BESTELL_NR_4                      
    ,MIAB_MENGE                              
    ,VIELFACH_KZ                             
    ,GESPERRT                                
    ,VERTEIL_KZ                              
    ,STATUS                                  
    ,EXPORT_NUMMER                           
    ,STATUS_EXPORT_STORE                     
    ,STATUS_EXPORT_MDLS                      
    ,ERST_PERS_NR                            
    ,ERST_DAT                                
    ,AEND_PERS_NR                            
    ,LETZ_AEND_DAT                                               
    ,PROJEKTARTIKEL_XD_ID
    ,BESTELLUNG_ZUGEORDNET
    ,markt_bestell_xd_id
    ) VALUES (
     ? --TID       1
    ,? --TID_LIEF  2 
    ,? --ART_NR    3                    
    ,? --VAR       4                   
    ,? --GEBI_NR   5              
    ,? --SUBSYS_ART_NR  6                          
    ,? --SOLL_MENGE_1     (default 0) 7                      
    ,? --SOLL_MENGE_2     (default 0) 8                       
    ,? --SOLL_MENGE_3     (default 0) 9                       
    ,? --SOLL_MENGE_4     (default 0) 10                       
    ,? --AKT_MENGE_1   11                          
    ,? --AKT_MENGE_2   12                          
    ,? --AKT_MENGE_3   13                         
    ,? --AKT_MENGE_4   14                          
    ,? --LETZTE_GES_MENGE   15                        
    ,? --MARKT_BESTELL_POS_1   (default 0) 16  
    ,? --MARKT_BESTELL_POS_2   (default 0) 17 
    ,? --MARKT_BESTELL_POS_3   (default 0) 18
    ,? --MARKT_BESTELL_POS_4   (default 0) 19
    ,? --MARKT_BESTELL_NR_1    (default 0) 20  
    ,? --MARKT_BESTELL_NR_2    (default 0) 21 
    ,? --MARKT_BESTELL_NR_3    (default 0) 22 
    ,? --MARKT_BESTELL_NR_4    (default 0) 23      
    ,? --MIAB_MENGE         (Above selected value)  24    
    ,? --VIELFACH_KZ        (Above selected value)  25  
    ,? --GESPERRT           (default 0 )  26
    ,? --VERTEIL_KZ         (default 0)   27                
    ,null --STATUS                                 
    ,? -- EXPORT_NUMMER   (default is 1)           28     
    ,? -- STATUS_EXPORT_STORE (defualt is INITIAL) 29                   
    ,? -- STATUS_EXPORT_MDLS  (defualt is INITIAL) 30                    
    ,?    -- ERST_PERS_NR   31                         
    ,?    -- ERST_DAT       32                         
    ,?    -- AEND_PERS_NR   33                         
    ,?    -- LETZ_AEND_DAT  34                                   
    ,?    -- PROJEKTARTIKEL_XD_ID 35                                   
    ,?   --BESTELLUNG_ZUGEORDNET 36
    ,?   --markt_bestell_xd_id 37
    )
"""
    insertDistQuery
  } //end of getInsertDistributeQuery

 
  /* Query to get the Moq and Factor for a given supp and article */
  var sqlToFetchMoqAndFactor = """
select vielf_kz, miab_menge, lief_nr
from MA_HIER_VAR_EK_GEBI_LIEF_DT 
where art_nr = ?
and var = ?
and gebi_nr = ?
and lief_nr = ?
and trunc(sysdate) between gueltig_ab and gueltig_bis 
and (hier_lfd = 0 or hier_lfd in (select hier_lfd from zb_vl where kz_aktiv = 1))
"""
  
  
   /* Query to get the sales line id by giving the sales line number */
  val sqlToFetchProjVlXdId = """
select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
    where b.PROJEKT_XD_ID = ?
    and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
    and b.status = ? 
"""
  
  
  /**
   * To get the header query based on the given filter criteria
   */
  def getArtDCStQueryHeader(filterParams: StockAssignSelectedEntity): String = {
    val result = """
	select distinct  zb_pred.bestell_dat, 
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
       zb_pred.hier_lfd,
       zbv.verteil_kz,
       zbv.tid,
       zbv.tid_lief,
       zpax.projektartikel_xd_id projArtId,
	   zbv.vorbest_art_xd_id,
       zbv.BESTELLUNG_ZUGEORDNET verteilt,	
       zbv.markt_bestell_art_xd_id stOrdArtId		  
	   ,zbv.markt_bestell_nr_1 as storeOrdNum  
   from zb_projektartikel_xd zpax, 
        zb_bestellung zb_pred,  --PRED
        zb_bkz_verteilung zbv
       -- ,zb_bestellung       zb 
       -- ,zb_lief_bestellung  zlb 
	where zpax.art_nr = zbv.art_nr
	   and zpax.var = zbv.var
	   and zpax.gebi_nr = zbv.gebi_nr       
	   and zb_pred.tid = zbv.tid        
	--   and zb.tid = zbv.tid_lief
   --  and zb.tid=zlb.tid
    -- and zb.bestell_typ = 'STOC'
   --  and zbv.art_nr = zlb.art_nr and zbv.var = zlb.var and zbv.gebi_nr = zlb.gebi_nr
   --  AND NVL (zlb.liefer_menge, zlb.bestell_menge) > GREATEST(NVL(zlb.verteilte_menge,0),0)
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
  def getArtDCStQueryForAnArticle(filterParams: StockAssignSelectedEntity = null, oige: (OIGroupEntity, ListBuffer[OIEntity])): String = {
    val result = getArtDCStQueryHeader(filterParams) +
      " and zbv.art_nr = " + oige._1.artNo + " and zbv.var = " + oige._1.varNo + " and zbv.gebi_nr = " + oige._1.bundleNo + "and zb_pred.lager_lief_nr = " + oige._1.dcNr +" "+
      "and zbv.tid in ("+(oige._2.map(_.distTid).mkString(","))+")"
    result
  } //end of getArtDCStQueryHeaderForReresh
  

  val updateOrdersStmt = """ UPDATE zb_lief_bestellung oa  SET verteilte_menge =  
    (SELECT SUM (CASE 
                            WHEN wa_box > 0 THEN wa_box * miab_menge 
                           WHEN wa_menge IS NOT NULL THEN wa_menge  
                           ELSE   NVL (akt_menge_1, 0) 
                           + NVL (akt_menge_2, 0)  
                           + NVL (akt_menge_4, 0) 
                   END )  
                           FROM zb_bkz_verteilung sa 
                       WHERE sa.tid_lief = oa.tid 
                       AND sa.art_nr = oa.art_nr 
                       AND sa.var = oa.var 
                       AND sa.gebi_nr = oa.gebi_nr), 
                       AEND_PERS_NR = ?, letz_aend_dat = ?
                       WHERE  oa.tid = ?
                       and oa.projektartikel_xd_id = ?  
   """

  val slHierLfdQuery = """
 select zv.hier_lfd sl_hier_lfd
 from zb_vl zv
      ,ZB_PROJEKTE_VL_XD zpvx
  where  1=1
  and zv.vl_id        = zpvx.vl_id
  and zv.sub_in_hier_lfd is null 
  and zpvx.projekt_xd_id = ?
  and kz_aktiv           = ?
"""

  def qry4Ords(isBBXDAuto:Boolean = false, puar: Int, ords4NewToOld:Boolean= false) = """
	         select
               zlb.art_nr artNr, 
		       zlb.var varNr,
		       zlb.gebi_nr gebiNr,
		       zb.lager_lief_nr dcNr,
		       zlb.vorbest_art_xd_id vorbestArtId,
		       zlb.tid              tid, 
		       zlb.bestell_nr       orderNo, 
		       zb.bestell_dat       orderDate, 
		       zb.liefer_dat        delDate,
		       zb.lief_nr           supplNo, 
		       zlb.bestell_menge    ordQty,
		       zlb.liefer_menge     recQty,
		       zlb.verteilte_menge  distQty,
		       zlb.VORBEST_ART_XD_ID ordArtId 
               from  zb_bestellung       zb 
                    ,zb_lief_bestellung  zlb 
               where 1=1
                 and zb.tid            =  zlb.tid
                 and zb.projekt_xd_id  = ? 
                 and zb.liefer_dat     <= trunc(?)
                 and zlb.projektartikel_xd_id        = ?
                 and zb.lager_lief_nr                = ?
                 and zb.BESTELL_TYP                  =  'STOC'
                 and zb.bestell_status               =  'EXP' """ +
                (if(!ords4NewToOld && RootApp.considerOnlyGRE(puar))"""AND (zlb.artikel_status) in ( 'GRE') """ else """ AND NVL (zlb.artikel_status, 'NEW') IN ( 'NEW','EXP','GRE') """)+  
               (if(isBBXDAuto) """AND NVL (zlb.liefer_menge, zlb.bestell_menge) > GREATEST(NVL(zlb.verteilte_menge,0),0)"""  else """ """)+
             """order by zb.LIEFER_DAT, zb.BESTELL_NR     
  """
          
            
   /* Query to get the sales line id by giving the sales line number */
  val sqlToFetchProjVlXdId4Rush = """
      select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
    where b.PROJEKT_XD_ID = ?
    and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
    and b.status != '""" + STATUS_CLO + """'
    """
    
    val updateExecId="""
       update   zb_bestellung set markt_bestell_xd_id=? where  tid =?
      """
def ordersCheckQry(tid:Long) = {""" select count(*) no_OfRec from zb_bkz_verteilung where tid = ? 
  and projektartikel_xd_id = ? and status_export_store = 'NEW' and status_export_mdls = 'NEW' """+ (if(tid != 0 )""" and  tid_lief = ? """ else """  and  tid_lief is null """)}
 val updateOrdDistQry = """ update zb_bkz_verteilung
                  set tid_lief= ?, --TID_LIEF seqid from ZB_bestellung
                  akt_menge_1 = ?,  -- akt_menge_1
                  akt_menge_2 = ?,  -- akt_menge_2
                  akt_menge_3 = ?,  -- akt_menge_3
                  akt_menge_4 = ?,  -- akt_menge_4
                  export_nummer = ?,  --export_nummer 1
                  status_export_store = ?,  --status_export_store NEW
                  status_export_mdls = ?, --status_export_mdls NEW
                  aend_pers_nr = ?,     -- last modified person 
                  letz_aend_dat = sysdate, --LastModifieddate
                    BESTELLUNG_ZUGEORDNET= ?,
                    MARKT_BESTELL_XD_ID= ?
                    where tid = ? -- Store TID seqid
                  and projektartikel_xd_id = ? -- project art id 
                    and (tid_lief = ? OR tid_lief is null) --update tid_lief null record
                    and status_export_store = 'NEW' and status_export_mdls = 'NEW'
                    and rownum < 2  """
}//end of class