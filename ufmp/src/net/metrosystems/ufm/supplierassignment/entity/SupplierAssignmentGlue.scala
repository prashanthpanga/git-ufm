package net.metrosystems.ufm.supplierassignment.entity

import scala.collection.mutable.HashMap
//import net.metrosystems.ufm.supplierassignment.entity.SuppAssArticleEntity
import net.metrosystems.base.persistence.DBGlue
import java.sql.Connection
import java.sql.ResultSet
import java.sql.SQLException
import java.sql.Types
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import java.sql.CallableStatement
import net.metrosystems.base.util.DateUtil
import java.util.Date
import java.util.Calendar
import net.metrosystems.ufm.supplierassignment.entity._
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable
case class SupplierAssignmentGlue() extends DBGlue[SuppAssSelectedEntity] {

  def defaultMapping = (rs : ResultSet) => new SuppAssSelectedEntity(rs.getInt("sg"), rs.getInt("puar"), rs.getInt("projektID"), rs.getInt("art_no"), rs.getInt("var_no"), rs.getInt("bundle_no"), rs.getString("sortText"), rs.getString("sizeText"), rs.getInt("subSys"), rs.getString("desc"), rs.getInt("cbb"), rs.getDate("orderDate"), rs.getDate("del_day_sid"), rs.getInt("cut_off_time"))

  def load(id: Int) = loadAll.head
  def loadAll() = _load("", Nil)
  def save(entity: SuppAssSelectedEntity) = {}

  val zbBkzVerteilungRecordExists = """
select b.art_nr 		artno
     , b.var			varno
     , b.gebi_nr		gebino
from zb_bestellung a, zb_bkz_verteilung b, zb_projektartikel_xd e
where a.tid = b.tid
and a.bestell_dat = trunc(?)
and a.erste_zweite_lief_kz in (?)
and a.bestell_typ = 'BBST'
and a.liefer_dat = trunc(?)    
and b.projektartikel_xd_id = e.projektartikel_xd_id
and e.projekt_xd_id = (?)
 and b.art_nr = ?
 and b.var = ?
 and b.gebi_nr = ?
 and rownum = 1
 order by b.art_nr, b.var, b.gebi_nr, a.lager_lief_nr, a.hier_lfd
"""
  
  def checkZbBkzVerteilungRecordsExists (articlesToCheck: List[SuppAssArtExEntity], suppAssFilterEntity : SuppAssFilterEntity, con: Connection ) : List[SuppAssArtExEntity] = {
    val nonExistingArticleList: ListBuffer[SuppAssArtExEntity] = ListBuffer()
    articlesToCheck.foreach(article => 
    try {

      val stmt = con.prepareStatement(zbBkzVerteilungRecordExists)
      stmt.setDate(1, DateUtil.toSqlDate(suppAssFilterEntity.orderDate))  // validation date for the order (ZB_BESTELLUNG)
      stmt.setInt(2, suppAssFilterEntity.cutOff)
      stmt.setDate(3, DateUtil.toSqlDate(suppAssFilterEntity.deliveryDayStore))  // Delivery Date Store
      stmt.setLong(4, suppAssFilterEntity.projectId)
      stmt.setInt(5, article.art_no)
      stmt.setInt(6, article.varnr)
      stmt.setInt(7, article.gebi_nr)
        
      val rs = stmt.executeQuery()
      var articleRecordsAlreadyExist = false
      while (rs.next()) {
        // if there is a record then the article has already entries and therefore does not need to be created.
        articleRecordsAlreadyExist = true
      } 
      if (!articleRecordsAlreadyExist) nonExistingArticleList.append(article)

    } catch {
      case sqlE: SQLException => {
        log.error("zbBkzVerteilungRecordExists Query Exceptions failed: " ,sqlE)
        log.error("zbBkzVerteilungRecordExists Query: " + sbRemStoc)
      }
      case e: Throwable => {
        log.error("zbBkzVerteilungRecordExists Query Exceptions failed:" ,e)
        log.error("zbBkzVerteilungRecordExists Exception: " + sbRemStoc)
      }
    } //end of try
    ) // end of for each article in list

    nonExistingArticleList.toList
  }
  
  def checkForMissingArticlesRecordsInDB (articlesToCheck : List[SuppAssArtExEntity], suppAssFilterEntity : SuppAssFilterEntity ) : List[SuppAssArtExEntity] = {
    val con = RootApp.datasource.getConnection()
    var missingArticles : List[SuppAssArtExEntity] = List()
    try {
    	missingArticles = checkZbBkzVerteilungRecordsExists(articlesToCheck, suppAssFilterEntity, con)
    } catch {
      case sqlE: SQLException => {
        log.error("checkForMissingArticlesRecordsInDB Query failed: " ,sqlE)
    }
      case e: Throwable => {
        log.error("checkForMissingArticlesRecordsInDB Exception:" ,e)
      }
    } finally {
      if (con != null) con.close()
    }
    missingArticles
  }
  
  
  /** 
   * This routine will search all articles which are created for Supplier Assignment by the nightrun
   * or are part of the Assortment.
   * Restrictions for the result list are: 
   * - Assortment
   * - Order Day
   * - Delivery Day DC
   * - Delivery Day Store 
   * - CutOff time
   * - and the Filter Criterias from the ArticleExchange Modal window 
   * 	- ArtNo
   * 	- Var
   * 	- SGNo
   * 	- ArticleDescription
   */
  def loadSuppAssArticle(filterEntity: ArtExchangeFilterEntity, suppAssFilterEntity: SuppAssFilterEntity): List[SuppAssArticleEntity] = {

    class ResultEntity(var tid: Int, var dc: Int, var hier_lfd: Int, var sid: Int, var delDate: Date, var artno: Int, var varno: Int, var gebino: Int, var moq: Float, var moqCode: Int, var wishQty1: Float, var wishQty2: Float, var wishQty3: Float, var wishQty4: Float, var assQty1: Float, var assQty2: Float, var assQty3: Float, var assQty4: Float, var marktBestellArtXdId: Int) {
      override def toString() = tid.toString() + " / " + dc.toString + " / " + hier_lfd.toString + " / " + sid.toString + " / " + artno.toString + " / " + varno.toString + " / " + gebino.toString + " / " + marktBestellArtXdId.toString

    }

    /**
     * Needed Steps to get Overall Information
     * 1. Load Article Information
     *    - Qty are sum Qty on Article Level
     * 2. Load depending DC Information as Child of Article
     * 	  - Qty are sum Qty on DC Level
     * 3. Load depending Store information as Child of DC
     */
    val saArticleE: ListBuffer[SuppAssArticleEntity] = ListBuffer()
    val saResultEntityList: ListBuffer[ResultEntity] = ListBuffer()
    var remStockEntityList: List[RemainingStockEntity] = List()
    
    val con = RootApp.datasource.getConnection()
    try {
      var additionalParameterCounter : Int = 7 //additional dynamic filter parameters start at number 6 as the other 5 are always needed 
      val stmt = con.prepareStatement(loadArticleEntitiesQuery(filterEntity))
      stmt.setDate(1, DateUtil.toSqlDate(suppAssFilterEntity.orderDate))  // validation date for the order (ZB_BESTELLUNG)
      stmt.setInt(2, suppAssFilterEntity.cutOff)
      stmt.setDate(3, DateUtil.toSqlDate(suppAssFilterEntity.deliveryDayStore))  // Delivery Date Store
      stmt.setDate(4, DateUtil.toSqlDate(suppAssFilterEntity.orderDate))  // validation date for MA_WW_DAT    
      stmt.setDate(5, DateUtil.toSqlDate(suppAssFilterEntity.orderDate))  // validation date for zb_rt_bkz2_view      
      stmt.setLong(6, suppAssFilterEntity.projectId)
      if (filterEntity.sgNo.isDefined) {stmt.setInt(additionalParameterCounter.intValue(),filterEntity.sgNo.get);additionalParameterCounter = additionalParameterCounter+1}
      if (filterEntity.artNo.isDefined) {filterEntity.getArticleNumberListAsInt.foreach(artNo => {stmt.setInt(additionalParameterCounter.intValue(),artNo);additionalParameterCounter = additionalParameterCounter+1})}
      if (filterEntity.varNo.isDefined) {stmt.setInt(additionalParameterCounter.intValue(),filterEntity.varNo.get);additionalParameterCounter = additionalParameterCounter+1}
      log.info(additionalParameterCounter.toString())
      if (filterEntity.articleDescription.isDefined) {
      stmt.setString(additionalParameterCounter.intValue(),filterEntity.articleDescription.get);
//      stmt.setString(additionalParameterCounter.intValue(),"%%%");
        log.info(filterEntity.articleDescription.get)
      additionalParameterCounter = additionalParameterCounter+1
      }      
      log.info(additionalParameterCounter.toString())
      

      val rs = stmt.executeQuery()

      while (rs.next()) {
        val tid = rs.getInt("tid")
        val dcNo = rs.getInt("dc")
        val hier_lfd = rs.getInt("hier_lfd")
        val sid = rs.getInt("sid")
        val delDate = rs.getDate("delDate")
        val artno = rs.getInt("artno")
        val varno = rs.getInt("varno")
        val gebino = rs.getInt("gebino")
        val moq = rs.getFloat("moq")
        val moqCode = rs.getInt("moqCode")
        val wishQty1 = rs.getFloat("wishQty1")
        val wishQty2 = rs.getFloat("wishQty2")
        val wishQty3 = rs.getFloat("wishQty3")
        val wishQty4 = rs.getFloat("wishQty4")
        val assQty1 = rs.getFloat("assQty1")
        val assQty2 = rs.getFloat("assQty2")
        val assQty3 = rs.getFloat("assQty3")
        val assQty4 = rs.getFloat("assQty4")
        val marktBestellArtXdId = rs.getInt("marktBestellArtXdId")        

        val resultEntity = new ResultEntity(tid, dcNo, hier_lfd, sid, delDate, artno, varno, gebino, moq, moqCode, wishQty1, wishQty2, wishQty3, wishQty4, assQty1, assQty2, assQty3, assQty4, marktBestellArtXdId)
//        log.info("resultEntity" + resultEntity.toString())
        saResultEntityList.append(resultEntity)
      } // end of while
      
      if (rs != null) rs.close()
      
      /**
       * load remaining quantities for all articles in the assortment. 
       */
    
      remStockEntityList = loadRemainingStock(suppAssFilterEntity,con)
      
    } catch {
      case sqlE: SQLException => {
        log.error("loadSuppAssArticle Query failed: " ,sqlE)
        log.error("loadSuppAssArticle Query: ")
      }
      case e: Throwable => {
        log.error("loadSuppAssArticle Exceptions failed:" ,e)
        log.error("loadSuppAssArticle Exception: ")
      }
    } finally {
      if (con != null) con.close()
    }
    log.info("loading of articles finished!")
    
    // create new article entity
    def createNewArticleEntity(
      articleNo: Int, varNo: Int, bundleNo: Int): SuppAssArticleEntity = {
      // get In memory data for article
      val avg = new ArtVarGeb(articleNo, varNo, bundleNo)
      val artInfo = RootApp.proxyMD.getArticleInfoMap(DateUtil.today, avg).get(avg)

      // create article 
      SuppAssArticleEntity(artInfo.get.projId.toInt //projArtId
      , artInfo.get.sgNr //sortgroup: Int
      , articleNo, varNo, artInfo.get.varDescription, bundleNo // bundleno
      
   , artInfo.get.subSysNr, artInfo.get.articleDescription, artInfo.get.sortText, artInfo.get.sizeText, artInfo.get.cntBundle, 0f //wishQty 	-> sumWishQty overall wish from Stores
      , 0f //assQty 	-> sumAssQty overall assigned Qty to Stores
      , 0f //qtyGap 	->sumQtyGap between sumWishQty - 
      , 0f //remQty 	-> StockQty 
      , 0f //pushQty todo clarify need
      )
    }

    // create new DC entity
    def createNewDCEntity(dcNo: Int, dcDescription: String, moq: Float, moqCode: Int): SuppAssDCEntity = {
      SuppAssDCEntity(dcNo, dcDescription //, var _dc: String			
      , moq //, var _moq : Float	
      , if (moqCode == 1) true else false //, var _orderFactor : JBoolean					
      , 0f //, var _wishQty : Float
      , 0f //, var _assQty : Float
      , 0f //, var _qtyGap : Float
      , 0f //, var _remQty : Float
      , null //, var _nfp : String
      , List() //, var distOrderNos:List[Int] = List()
      , null //, var stEntities: ListBuffer[SuppAssStoreEntity] = new ListBuffer() 
      //, var orderList: ListBuffer[SuppAssOrderEntity] = new ListBuffer()
      //, var ordStMap: HashMap[Int, ListBuffer[SplitEntity]] = new HashMap()
      )
    }

    // create new store entity
    def createNewStoreEntity(dcNo: Int, sid: Int, fixed: Boolean, storeName: String, wishQty1: Float, wishQty2: Float, wishQty3: Float, wishQty4: Float, assQty1: Float, assQty2: Float, assQty3: Float, assQty4: Float, hierLfd: Int, tid: Int, tidLief: Int, marktBestellArtXdId: Int, article:(Int,Int,Int)): SuppAssStoreEntity = {
      val storeEntity = SuppAssStoreEntity(dcNo //var _dcNumber : Int
      , sid //var _sid : Int
      , false //var _fixed : Boolean
      , null //var _storeName : String    						 
      , wishQty1 //var _wishQty1 : Float
      , wishQty2 //var _wishQty2 : Float
      , wishQty3 //var _wishQty3 : Float
      , wishQty4 //var _wishQty4 : Float    						 
      , assQty1 //var _assQty1  : Float
      , assQty2 //var _assQty2  : Float
      , assQty3 //var _assQty3  : Float
      , assQty4 //var _assQty4  : Float    						 
      , 0 //var _qtyGap   : Float  // set it to 0 because it will later be set via evaluateCalcFields() so calculation is only done once
      , hierLfd //var hier_lfd: Int = -1
      , tid //var tid: Int = -1
      , -1 //var tid_lief: Int = -1
      , marktBestellArtXdId //var marktBestellArtXdId: Int
      )
      // Added new Property AVG in Entity
      storeEntity.avg =  ArtVarGeb(article._1, article._2, article._3)
      storeEntity.evaluateCalcFields // this methods set the cumulated assigned/wish quantity and the gap
      storeEntity
    }


    
    /**
     * now start to create the value objects holding article/DC/Store information and relations
     */
    
    log.info("start grouping")
    // group result list into a map of articles
    val groupedArticles = saResultEntityList.groupBy(e => (e.artno, e.varno, e.gebino))
    groupedArticles.foreach {
      article =>
        // create list for DC Entities for each article
        val dcList: ListBuffer[SuppAssDCEntity] = ListBuffer()
        // group the result rows for an article into DCs 
        val groupedDC = article._2.groupBy(_.dc)
        groupedDC.foreach {
          dc =>
            // create list for store entities for each DC
            val storeList: ListBuffer[SuppAssStoreEntity] = ListBuffer()
            dc._2.groupBy(ele => ele.sid).foreach { ele =>
              {
                val assQty = ele._2.foldLeft(0f)(_ + _.assQty1)
                val store = ele._2.head
                // create Store Entities
                // log.debug("Article: " + store.artno + " DC: " + store.dc + " HierLfd: " + store.hier_lfd)

                storeList.append(createNewStoreEntity(
                  store.dc, store.sid, false, null, store.wishQty1, store.wishQty2, store.wishQty3, store.wishQty4, assQty, store.assQty2, store.assQty3, store.assQty4, store.hier_lfd, store.tid, -1, store.marktBestellArtXdId, article._1))

              }
            }
   /*         dc._2.foreach {
              store =>
                // create Store Entities
//                log.debug("Article: " + store.artno + " DC: " + store.dc + " HierLfd: " + store.hier_lfd)
                storeList.append(createNewStoreEntity(
                  store.dc, store.sid, false, null, store.wishQty1, store.wishQty2, store.wishQty3, store.wishQty4, store.assQty1, store.assQty2, store.assQty3, store.assQty4, store.hier_lfd, store.tid, -1, store.marktBestellArtXdId, article._1))
            } // end of store loop
     */       // create DC entity and add list of store entities to DC. just take one from the list of grouped DCs (e.g. last one)
            val dcEntity: SuppAssDCEntity = createNewDCEntity(dc._2.last.dc, null, dc._2.last.moq, dc._2.last.moqCode)
            dcEntity.stEntities = storeList
            // add remaining stock information
            val remStockList = remStockEntityList.filter(remStockEntity => (remStockEntity.avg == new ArtVarGeb(article._2.last.artno, article._2.last.varno, article._2.last.gebino)) && (remStockEntity.lager_lief_nr == dcEntity._dcno) )
            // as the SQL for RemStock retrievement is already grouping on DC level 
            // we know that there is only one entry for a DC in the list and thus take it via .head method
            // should the list be empty then set remStock to 0
            dcEntity.remQty = if ( remStockList.isEmpty )0 else remStockList.head.remStk 
            dcEntity.evaluateCalcFields
            dcList.append(dcEntity)
        } // end of DC loop
        // create Article Entity. just take one from the list of grouped articles (e.g. last one)
        val articleEntity: SuppAssArticleEntity = createNewArticleEntity(article._2.last.artno, article._2.last.varno, article._2.last.gebino)
        // add DC list to Article
        articleEntity.dcEntities = dcList
        articleEntity.evaluateCalcFields
        saArticleE.append(articleEntity)
    } // end of article loop
    log.info("finished grouping")
    log.info(" saArticleE " + saArticleE.size)

    saArticleE.toList
  }

  def loadArticleEntitiesQuery(filterEntity : ArtExchangeFilterEntity) : String  = {
  log.info(filterEntity.toString())
  val articleInfoQuery : String = """
select distinct a.tid 			tid
     , a.lager_lief_nr 	dc
     , a.hier_lfd		hier_lfd
     , d.bkz            sid
     , a.liefer_dat 	delDate
     , b.art_nr 		artno
     , b.var			varno
     , b.gebi_nr		gebino
     , nvl(b.soll_menge_1,0)	wishQty1
     , b.soll_menge_2	wishQty2
     , b.soll_menge_3	wishQty3
     , b.soll_menge_4	wishQty4
     , miab_menge		moq
     , vielfach_kz		moqCode
     , b.akt_menge_1	assQty1
     , b.akt_menge_2	assQty2
     , b.akt_menge_3	assQty3
     , b.akt_menge_4	assQty4
	 , b.markt_bestell_art_xd_id marktBestellArtXdId
from zb_bestellung a, zb_bkz_verteilung b, ma_ww_dat c, zb_rt_bkz2_view d, zb_projektartikel_xd e
where a.tid = b.tid
and a.bestell_dat = trunc(?)
and a.erste_zweite_lief_kz in (?)
and a.bestell_typ = 'BBST'
and a.liefer_dat = trunc(?)    
and b.art_nr = c.art_nr 
and trunc(?) between c.gueltig_ab and c.gueltig_bis
and a.hier_lfd = d.hier_lfd 
and trunc(?) between d.gueltig_ab and d.gueltig_bis
and b.projektartikel_xd_id = e.projektartikel_xd_id
and e.projekt_xd_id = (?)
"""
    val articleInfoQueryDynamicWhereClause : StringBuffer = new StringBuffer
    if (filterEntity.sgNo.isDefined)  articleInfoQueryDynamicWhereClause.append(""" and c.MDM_SORT_GRUPP_NR = ? """)
    if (filterEntity.artNo.isDefined) {

      if (filterEntity.artNo.get.contains(";")) {
	      articleInfoQueryDynamicWhereClause.append(""" and b.art_nr in (?""")
	      if (filterEntity.getArticleNumberListAsInt.size > 1) {
	        for (a <- 2 to filterEntity.getArticleNumberListAsInt.size) {
	          articleInfoQueryDynamicWhereClause.append(""",?""")
	        }
	      }
	      articleInfoQueryDynamicWhereClause.append(""" ) """)  
      }
      else if (filterEntity.artNo.get.contains(">") || filterEntity.artNo.get.contains("<") || filterEntity.artNo.get.contains("=")) articleInfoQueryDynamicWhereClause.append(""" and b.art_nr """+filterEntity.artNo.get)  
      else if (filterEntity.artNo.get.contains("%")) articleInfoQueryDynamicWhereClause.append(""" and b.art_nr like '"""+filterEntity.artNo.get+"""'""")
      else articleInfoQueryDynamicWhereClause.append(""" and b.art_nr = ? """)
        
      
    }
    if (filterEntity.varNo.isDefined)  articleInfoQueryDynamicWhereClause.append(""" and b.var = ? """)
    if (filterEntity.articleDescription.isDefined)  articleInfoQueryDynamicWhereClause.append(""" and c.ART_BEZ like ? """)    
    val articleInfoQueryOrderClause = """ order by b.art_nr, b.var, b.gebi_nr, a.lager_lief_nr, a.hier_lfd"""
   val finalQuery = articleInfoQuery + articleInfoQueryDynamicWhereClause.toString() + articleInfoQueryOrderClause
   log.info(finalQuery)
   finalQuery
  }

  
  
  def loadRemainingStock(suppAssFilterEntity: SuppAssFilterEntity): List[RemainingStockEntity] = {
    val con = RootApp.datasource.getConnection()
    var remStockList : List[RemainingStockEntity] = new ListBuffer().toList 
    try {
    	remStockList = loadRemainingStock(suppAssFilterEntity, con)
    } catch {
      case sqlE: SQLException => {
        log.error("loadRemainingStock Query failed: " ,sqlE)
    }
      case e: Throwable => {
        log.error("loadRemainingStock Exceptions failed:" ,e)
      }
    } finally {
      if (con != null) con.close()
    }
    remStockList

  }

  
  /**
   * To get the list of remaining stock for the articles of a given assortment
   */
  def loadRemainingStock(suppAssFilterEntity: SuppAssFilterEntity, con: Connection): List[RemainingStockEntity] = {
  
    val sEnti: ListBuffer[RemainingStockEntity] = new ListBuffer()
    try {

      val pstmnt = con.prepareStatement(sbRemStoc)

     // pstmnt.setDate(1, DateUtil.toSqlDate(suppAssFilterEntity.orderDate))
      // pstmnt.setDate(2, DateUtil.toSqlDate(suppAssFilterEntity.orderDate))
      pstmnt.setLong(1, suppAssFilterEntity.projectId)
      pstmnt.setDate(2, DateUtil.toSqlDate(suppAssFilterEntity.deliveryDayDC))
        
      val rs = pstmnt.executeQuery()
  
      while (rs.next()) {
        val art_nr = rs.getInt("artno")
        val varno = rs.getInt("varno")
        val gebino = rs.getInt("gebino")
        val dc = rs.getInt("dcno")
        val remstock = rs.getInt("remStk")
        val oldestDelDay = rs.getDate("oldestDelDay")
        
        sEnti += RemainingStockEntity(art_nr,varno,gebino, new ArtVarGeb(art_nr,varno,gebino),dc,remstock,oldestDelDay)
      } 
      log.info("sbRemStoc: " + sEnti.size )

    } catch {
      case sqlE: SQLException => {
        log.error("sbRemStoc Query Exceptions failed: " ,sqlE)
        log.error("sbRemStoc Query: " + sbRemStoc)
      }
      case e: Throwable => {
        log.error("sbRemStoc Query Exceptions failed:" ,e)
        log.error("sbRemStoc Exception: " + sbRemStoc)
      }
    } //end of try

    sEnti.toList
  } //en of loadSuppAssSelStores       
    

 
 val sbRemStoc = """ 
  SELECT   oa.art_nr AS artno, oa.var AS varno, oa.gebi_nr AS gebino, o.lager_lief_nr AS dcno,
         SUM (NVL (oa.liefer_menge, oa.bestell_menge) - NVL (oa.verteilte_menge, 0)) AS remstk,
         MIN (o.liefer_dat) AS oldestdelday
    FROM zb_bestellung o, zb_lief_bestellung oa
   WHERE 1 = 1
     AND o.tid = oa.tid
     AND o.bestell_typ = 'STOC'
     AND o.bestell_status = 'EXP'
     AND oa.artikel_status IN ('GRE', 'EXP')
     AND NVL (oa.liefer_menge, oa.bestell_menge) - NVL (oa.verteilte_menge, 0) > 0
     AND o.projekt_xd_id = ?
     AND o.liefer_dat <= TRUNC (?)
GROUP BY oa.art_nr, oa.var, oa.gebi_nr, o.lager_lief_nr"""  

  
  
   def loadStoreOrderQuantities(suppAssFilterEntity: SuppAssFilterEntity): List[StoreOrderQuantityEntity] = {
    val con = RootApp.datasource.getConnection()
    var storeOrderQuantityList : List[StoreOrderQuantityEntity] = new ListBuffer().toList 
    try {
    	storeOrderQuantityList = loadStoreOrderQuantities(suppAssFilterEntity, con)
    } catch {
      case sqlE: SQLException => {
        log.error("loadStoreOrderQuantities Query failed: " ,sqlE)
    }
      case e: Throwable => {
        log.error("loadStoreOrderQuantities Exceptions failed:" ,e)
      }
    } finally {
      if (con != null) con.close()
    }
    storeOrderQuantityList

  }
  
  /**
   * To get the list of remaining stock for the articles of a given assortment
   */
  def loadStoreOrderQuantities(suppAssFilterEntity: SuppAssFilterEntity, con: Connection): List[StoreOrderQuantityEntity] = {
  
    val storeOrderQuantityList: ListBuffer[StoreOrderQuantityEntity] = new ListBuffer()
    try {

      val pstmnt = con.prepareStatement(storeOrderQuantityQuery)

      pstmnt.setDate(1, DateUtil.toSqlDate(suppAssFilterEntity.orderDate))
      pstmnt.setLong(2, suppAssFilterEntity.projectId)
      pstmnt.setInt(3, suppAssFilterEntity.cutOff)
      pstmnt.setDate(4, DateUtil.toSqlDate(suppAssFilterEntity.deliveryDayStore))
        
      val rs = pstmnt.executeQuery()
  
      while (rs.next()) {
        val art_nr = rs.getInt("artno")
        val varno = rs.getInt("varno")
        val gebino = rs.getInt("gebino")
        val dc = rs.getInt("dcno")
        val storeOrderQuantity = rs.getInt("storeorderquantity")
        
        storeOrderQuantityList += StoreOrderQuantityEntity(art_nr,varno,gebino, new ArtVarGeb(art_nr,varno,gebino),dc,storeOrderQuantity)
      } 
      log.info("storeOrderQuantityList size: " + storeOrderQuantityList.size )

    } catch {
      case sqlE: SQLException => {
        log.error("loadStoreOrderQuantities Query Exceptions failed: " ,sqlE)
        log.error("loadStoreOrderQuantities Query: " + storeOrderQuantityQuery)
      }
      case e: Throwable => {
        log.error("loadStoreOrderQuantities Query Exceptions failed:" ,e)
        log.error("loadStoreOrderQuantities Exception: " + storeOrderQuantityQuery)
      }
    } //end of try

    storeOrderQuantityList.toList
  } //end of loadStoreOrderQuantities       
  
val storeOrderQuantityQuery = """
 select bkz.art_nr artno, bkz.var varno, bkz.gebi_nr gebino, best.lager_lief_nr dcno, sum(bkz.soll_menge_1) storeorderquantity
 from zb_bestellung best, zb_bkz_verteilung bkz, zb_projektartikel_xd projart
 where best.bestell_typ = 'BBST'
 and best.bestell_dat = ?
 and best.tid = bkz.tid
 and nvl(bkz.soll_menge_1,0) > 0
 and bkz.art_nr = projart.art_nr
 and bkz.var = projart.var
 and bkz.gebi_nr =  projart.gebi_nr
 and trunc(sysdate) between projart.gueltig_ab and projart.gueltig_bis
 and projart.projekt_xd_id = ?
 and best.erste_zweite_lief_kz = ?
 and best.liefer_dat = ?  
 group by bkz.art_nr, bkz.var, bkz.gebi_nr, best.lager_lief_nr
"""
  
  
  
def saveArticleExchange(articleList : List[SuppAssArticleEntity]) : Boolean = {
    var saveSuccessful = false
    val suppAssStoreGlue = new SuppAssStoreGlue()
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false);      
      articleList.foreach(article => {
        article.dcEntities.foreach(dcEntity => {
          dcEntity.stEntities.filter(storeEntity => (storeEntity.getChangeType == StateChangeType.UPDATE)).foreach(updatedStoreEntity => {
            suppAssStoreGlue.save(updatedStoreEntity, con)
          })
        })
      })
      con.commit()
      log.info("ArticleExchange was successful commited into the database")
    } catch {
      case sqlE: SQLException => {
        con.rollback()
        log.error("saveArticleExchange SQLException: " ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
    	con.rollback()        
        log.error("saveArticleExchange Exception:" ,e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
  
  saveSuccessful
}
  
  
}