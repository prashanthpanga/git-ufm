
package net.metrosystems.ufm.stockassignment.entity

import java.sql.Connection
import java.sql.ResultSet
import java.sql.SQLException
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.masterdata.ArticleInfoGlue
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil.getDate
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppGlue
import scala.collection.immutable.{ HashMap => IMHMap }
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.HashMap
import net.metrosystems.base.util.DateUtil._
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.base.util.DateUtil
import java.util.Date
import java.sql.PreparedStatement
import net.metrosystems.base.web.RootAppConstants
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.UFMLogger
import StockAssignmentArticleGlue.log 
import net.metrosystems.test.stockassignshow.StockAssignmentFilter
import net.metrosystems.ufm.stockassignment.comp.StockAssignmentSetFilter

object StockAssignmentArticleGlue {
	val log = UFMLogger.namedLog(classOf[StockAssignmentArticleGlue].getCanonicalName())	
}

@serializable
class StockAssignmentArticleGlue() extends DBGlue[StockAssignArticleEntity] {

  def defaultMapping = (rs: ResultSet) => new StockAssignArticleEntity(
    0,
    (Option(rs.getInt("SG")).getOrElse(0)),
  
    (Option(rs.getInt("artnumber")).getOrElse(0)),
    (Option(rs.getInt("varnumber")).getOrElse(0)),
    "abc",
    (Option(rs.getInt("gebinumber")).getOrElse(0)),
    (Option(rs.getInt("subsysno")).getOrElse(0)),
    "xyz",
    (Option(rs.getString("sortText")).getOrElse("")),
    "",
    (Option(rs.getString("sizeText")).getOrElse("")),
    (Option(rs.getInt("cbb")).getOrElse(0)),
    (Option(rs.getFloat("strqty")).getOrElse(0)),
    (Option(rs.getFloat("assignstkqty")).getOrElse(0)),
    (Option(rs.getFloat("qtygap")).getOrElse(0)),
    0,
    0,
    0)

  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head 
  def save() = {}
  def save(entitiy: StockAssignArticleEntity) = {}
  def update(entity: StockAssignArticleEntity) = {}
  var storeGlue = new StockAssignStoreGlue()
  val BATCH_SIZE = 50
  var filterEntity=0
  /**
   * To get the list of all new articles to display it to AddArticle dialog.
   */
  def getNewArticles(filter: StockAssignSelectedEntity): ListBuffer[StockAssignAddArtEntity] = {
    val con = RootApp.datasource.getConnection()
    var liResult = new ListBuffer[StockAssignAddArtEntity]()
    try {
	var filterEntity=filter.puar.toInt
      /* Article DC St master  data Refresh is skipping after De performance issue in STAS*/
      var artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filter.orderDay, null, false)
      var mdResult = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO")
        && ele.projId == filter.projektID && ele.bkCode <= 2 &&
        (filter.orderDay.compareTo(ele.fromDt) >= 0 && filter.orderDay.compareTo(ele.toDt) <= 0)))

      var mdAvgLi = mdResult.map(ele => ele.avg).removeDuplicates
      log.debug(" No of articles fetched from MD:" + mdAvgLi.size)

      var dbAvgLi = ListBuffer[ArtVarGeb]()
      val stmnt = con.prepareStatement(newAticleListQuery.toString())

      //stmnt.setInt(1, filter.projektID)
      stmnt.setInt(1, filter.projektID)
      stmnt.setDate(2, toSqlDate(filter.orderDay))
      stmnt.setDate(3, toSqlDate(getDate(filter.deliveryDaySID)))
      stmnt.setString(4, RootAppConstants.STAS_TYP)
      log.debug(" Query for new articles:" + newAticleListQuery.toString())
      val rs = stmnt.executeQuery()
      while (rs.next()) { dbAvgLi.append(ArtVarGeb(rs.getInt("art_nr"), rs.getInt("var_nr"), rs.getInt("gebi_nr"))) } //end of while			
      /* Close the result set */
      if (rs != null) rs.close()

      var liReqAvg = mdAvgLi diff dbAvgLi.toList
      liReqAvg.foreach(avg => {
        /* Article  master  data Refresh is skipping after De performance issue in STAS*/
        val odArtMap = RootApp.proxyMD.getArticleInfoMap(filter.orderDay, avg, null, false)
        if (odArtMap != None && odArtMap.get(avg) != None) {
          var artMDEnty = odArtMap.get(avg).get
          var sg = artMDEnty.sgNr
          var desc = artMDEnty.articleDescription
          var promotion = artMDEnty.webinfo
          var merchgroup=artMDEnty.merchandiseGroup
          var info = artMDEnty.info

          var addArtEnty = StockAssignAddArtEntity()
          //new StockAssignAddArtEntity(false, sg, avg.artNo, desc, avg.varNo, avg.gebNo, palFact, promotion, info)
          addArtEnty.isSelected = false
          addArtEnty.sortGroup = sg
          addArtEnty.description = desc;
          addArtEnty.variantNumber = avg.varNo
          addArtEnty.gebiNumber = avg.gebNo
          addArtEnty.promotion = promotion
          addArtEnty.info=info
          addArtEnty.cbb=artMDEnty.cntBundle
          addArtEnty.subsys=artMDEnty.subSysNr
          addArtEnty.bundle=avg.gebNo
          addArtEnty.sortText=artMDEnty.sortText
		  addArtEnty.fullsortText=if(getsortFullText(avg.artNo,avg.varNo,filter)!=null) getsortFullText(avg.artNo,avg.varNo,filter) else ""
          addArtEnty.sizeText=artMDEnty.sizeText
          addArtEnty.articleNumber=avg.artNo
          //addArtEnty.bundle=avg.

          liResult.append(addArtEnty)
        } else {
          log.error(avg + ": Article is not found in master data, ProxyMD")
        }
      })
      log.debug(" No of articles fetched from DB:" + dbAvgLi.size)

    } catch {
      case sqlE: SQLException => {
        log.error("getNewArticles is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getNewArticles is failed:" ,e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try

    liResult
  } //end of getNewArtilces  

  /**
   * To insert a new article, and will be used in add article functionality.
   */
  def insertArticle(artEnty: StockAssignArticleEntity, filter: StockAssignSelectedEntity, con: Connection): Boolean = {
    var result = false
    var insertQuery: String = ""
    var deleteDistRecQuery = ""
    try {
      /* Insert header table records and get the TID back form DB */
      insertSTASRecord(artEnty, filter, con)

      /* Insert query for left table record, zb_bkz_verteilung */
      insertQuery = getInsertDistributeQuery()
      deleteDistRecQuery = storeGlue.deleteStoreQuery

      /* Prepare the insert statement for zb_bkz_verteilung */
      val pstmtAdd = con.prepareStatement(insertQuery)
      val pstmtDelete = con.prepareStatement(deleteDistRecQuery)

      /* Iterate through ordStMap of DC, to re-insert the distribution records */
      artEnty.dcEntities.foreach(dcEnty => {
        /* Prepare required input data */
        val stMap = dcEnty.stEntities.groupBy(_.hier_lfd)
        val orderMap = dcEnty.orderList.groupBy(_.ordNo)
        /**If no stock orders are exist, create a dummy distribution with tid_lief null like night run*/
        if (orderMap.isEmpty && !stMap.isEmpty) {
          dcEnty.stEntities.foreach(storeEnty => {
            val isInserted = insertArtDistRecord(con, pstmtAdd,null, None, dummyDistribution, storeEnty, dcEnty, artEnty, filter, "ADD", true)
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
                  val isDeleted = storeGlue.deleteStore(pstmtDelete, splitEnty, stEntyOption.get, artEnty, runBatchExec, filter.loggedInUserID)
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
                  val isDeleted = storeGlue.deleteStore(pstmtDelete, splitEnty, stEntyOption.get, artEnty, runBatchExec, filter.loggedInUserID)
                  if (!isDeleted) log.debug("INSERT ART: The distribution record for split [" + splitEnty + "] is not DELETED, for article:" + artEnty.avg)
                } //end of store none check.
              })
              /* Loop through each split entity, and insert rec for eligible splits, zero assigned qty 
							 * store splits will also be considered for insert these records can be filtered in getStoreEnty method*/
              lbSplitEnty.foreach(splitEnty => {
                /* Get the eligible sore entity */
                var stEntyOption = getStoreEnty(stMap, splitEnty.storeId, false)
                if (stEntyOption != None) {
                    val isInserted = insertArtDistRecord(con, pstmtAdd,null, Some(stkOrderEnty), splitEnty, stEntyOption.get, dcEnty, artEnty, filter, "ADD", true)
                  if (!isInserted) log.error("The distribution record for split [" + splitEnty + "] is not INSERTED, for article:" + artEnty.avg)
                } //end of store none check.
              })
            }
            /* To update the remaining quantity for all orders */
            updateRemQty(stkOrderEnty, artEnty, con, filter.loggedInUserID)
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
  } //end of insertArticle 

 

  def dummyDistribution = SplitEntity(0, 0, 0, 0, 0, 0, 0)

  /**
   * To insert a new header record of into ZB_BESTELLUNG if it is not already exists with type STAS
   */
  def insertSTASRecord(parent: StockAssignArticleEntity, filter: StockAssignSelectedEntity, con: Connection): Boolean = {
    var result = false
    var insertQuery = ""
    try {
      /* Get the required insert query to insert records in zb_bestellung */
      insertQuery = getInsertSTASQuery(parent)
      val pstmt = con.prepareStatement(insertQuery)
      val eksgID = getEksgId(con, filter.puar)

      parent.dcEntities.foreach(dcEnty => {
        dcEnty.stEntities.foreach(stEnty => {
          /* Check if the record is already exists in header table */
          var distTID = getDistributionTid(stEnty, filter, con)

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
            pstmt.setTimestamp(11, utilDateToSqlTimestamp())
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

  /**
   * To do the article distribution for an updated article.
   * basically after removing the article, this method will be called to do the re-distribution of an article with new values.
   */
  def doArticleUpdation(artEnty: StockAssignArticleEntity, filter: StockAssignSelectedEntity, con: Connection): Boolean = {
    var result = false
    /* update query for left table record, zb_bkz_verteilung */
    /* Prepare the update statement for zb_bkz_verteilung */
    val pstmtUpdate = con.prepareStatement(storeGlue.updateStoreQuery)
    val pstmtDelete = con.prepareStatement(storeGlue.deleteStoreQuery)
    val pstmtOrdDistUpdate = con.prepareStatement(updateOrdDistQry)
    val pstmtOrdDistAdd = con.prepareStatement(getInsertDistributeQuery)
    //Redesign change
    //val pstmtLegacyAdd = con.prepareStatement(getLegacyInsertDistributionQuery())

    /*excahnge artcile:20121128:BSR:1EGT97604*/
    val pstmtStoreWishUpdate = con.prepareStatement(storeGlue.updateStoreWishQuery)
    try {
      /* Iterate through ordStMap of DC, to re-insert the distribution records */
      artEnty.dcEntities.foreach(dcEnty => {
        /* Prepare required input data */
        val stMap = dcEnty.stEntities.groupBy(_.hier_lfd)
        val orderMap = dcEnty.orderList.groupBy(_.ordNo)

        for ((ordId, lbSplitEnty) <- dcEnty.ordStMap) {
          /* Insert a dist rec for each ordid and split enty */
          val lbOrdOption = orderMap.get(ordId)
          if (lbOrdOption != None) {
            /* Get the related stock order entity */
            var stkOrderEnty = lbOrdOption.get(0)

            if (stkOrderEnty.getChangeType == StateChangeType.ADD && !(dcEnty.distOrderNos.contains(stkOrderEnty.ordNo))) {
              /* Do insert operation in the legacy operation, it will inturn insert the the distribution records */
              lbSplitEnty.foreach(splitEnty => {
                var stEntyOption = getStoreEnty(stMap, splitEnty.storeId)
                if (stEntyOption != None) {
                  var runBatchExec = canRunBatchExecution(lbSplitEnty, splitEnty)
                  //New data modal adaption
                  //val isInserted = storeGlue.insertLegacyArtDistRecord(con, pstmtLegacyAdd, Some(stkOrderEnty), splitEnty, stEntyOption.get, dcEnty, artEnty, filter, "UPDATE", runBatchExec)
                  val isInserted = insertArtDistOrdRecord(con, pstmtOrdDistAdd, pstmtOrdDistUpdate, Some(stkOrderEnty), splitEnty, stEntyOption.get, dcEnty, artEnty, filter, "UPDATE", runBatchExec)
                  if (!isInserted) log.error("ADD: The distribution record for split [" + splitEnty + "] is not INSERTED, for article:" + artEnty.avg)
                } else {//end of store none check.
                	//IM21162601
                	log.error("ADD: The distribution record for split [" + splitEnty 
            			+ "] is not INSERTED, for article:" + artEnty.avg + " because isn't available into map " + stMap)
                }
              })
            } else {
              /* Filter the ADD state SplitEntities, and insert into legacy tables 
							 * Fix as part of IM20757505 */
              val lbADDSplitEnty = lbSplitEnty.filter(_.getChangeType == StateChangeType.ADD)
              lbADDSplitEnty.foreach(splitEnty => {
                /* Get the sore entity */
                var stEntyOption = getStoreEnty(stMap, splitEnty.storeId)
                if (stEntyOption != None) {
                  var runBatchExec = canRunBatchExecution(lbADDSplitEnty, splitEnty)
                  //New data modal adaption
                  //val isInserted = storeGlue.insertLegacyArtDistRecord(con, pstmtLegacyAdd, Some(stkOrderEnty), splitEnty, stEntyOption.get, dcEnty, artEnty, filter, "UPDATE", runBatchExec)
                  val isInserted = insertArtDistOrdRecord(con, pstmtOrdDistAdd, pstmtOrdDistUpdate, Some(stkOrderEnty), splitEnty, stEntyOption.get, dcEnty, artEnty, filter, "UPDATE", runBatchExec)
                  if (!isInserted) log.error("UPD-ADD: The distribution record for split [" + splitEnty + "] is not INSERTED, for article:" + artEnty.avg)
                }else {//end of store none check.
                	//IM21162601
                	log.error("UPD-ADD: The distribution record for split [" + splitEnty 
            			+ "] is not INSERTED, for article:" + artEnty.avg + " because isn't available into map " + stMap)
                }
              })

              val lbUPDSplitEnty = lbSplitEnty.filterNot(_.getChangeType == StateChangeType.ADD)
              lbUPDSplitEnty.foreach(splitEnty => {
                /* Get the sore entity */
                var stEntyOption = getStoreEnty(stMap, splitEnty.storeId)
                if (stEntyOption != None) {
                  var runBatchExec = canRunBatchExecution(lbUPDSplitEnty, splitEnty)
                  val isUpdated = storeGlue.updateStore(pstmtUpdate, splitEnty, stEntyOption.get, artEnty, runBatchExec, filter.loggedInUserID, stkOrderEnty.isSelected, pstmtStoreWishUpdate)
                  if (!isUpdated) log.error("UPD: The distribution record for split [" + splitEnty + "] is not UPDATED, for article:" + artEnty.avg)
                } else { //end of store none check.
                	//IM21162601
                	log.error("UPD: The distribution record for split [" + splitEnty 
        				+ "] is not UPDATED, for article:" + artEnty.avg + " because isn't available into map " + stMap)
                }
              })
            } //end of order state change type check.

            /* To update the remaining quantity for both existing and newly added order */
            updateRemQty(stkOrderEnty, artEnty, con, filter.loggedInUserID)
          } //end of order none check.{
          else { /// NONE case

            //1EGT97604- Implementation of an article exchange functionality		
            /* This case is existing order, Loop through each split entity, and update the distributed records */
            lbSplitEnty.foreach(splitEnty => {
              /* Get the sore entity */
              var stEntyOption = getStoreEnty(stMap, splitEnty.storeId)
              if (stEntyOption != None) {
                val isUpdated = storeGlue.updateOnlyStoreWish(splitEnty, stEntyOption.get, artEnty, filter.loggedInUserID, pstmtStoreWishUpdate)
                if (!isUpdated) log.error("UPD: The distribution record for split [" + splitEnty + "] is not UPDATED, for article:" + artEnty.avg)
              } //end of store none check.
            })
          }
        } //end of ordStMap iteration.
      }) //end of dc loop

      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("doArticleUpdation is failed for Article:" + artEnty.avg ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("doArticleUpdation is failed for Article:" + artEnty.avg ,e)
        throw e
      }
    } finally {
      if (pstmtUpdate != null) pstmtUpdate.close()
      if (pstmtDelete != null) pstmtDelete.close()
      if (pstmtOrdDistUpdate != null) pstmtOrdDistUpdate.close()
      if (pstmtStoreWishUpdate != null) pstmtStoreWishUpdate.close()
      log.info("doArticleUpdation for Artilce:" + artEnty.avg + " status:" + result)
    } //end of try

    result
  } //end of insertArtDistRecord

  /**
   * To know whether the assigned records in batch need to be executed or not.
   */
  def canRunBatchExecution(lbSplitEnty: ListBuffer[SplitEntity], splitEnty: SplitEntity): Boolean = {
    var runBatchExec = false
    val currIndex = (lbSplitEnty.indexOf(splitEnty) + 1)
    runBatchExec = ((currIndex % BATCH_SIZE == 0) || (lbSplitEnty.size == currIndex))
    runBatchExec
  }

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

  /**
   * To insert a new record of into ZB_BKZ_VERTEILUNG
   */
  def insertArtDistOrdRecord(con: Connection, pstmtAdd: PreparedStatement, pstmtUpd: PreparedStatement, stkOrderEnty: Option[StockOrderEntity], spEnty: SplitEntity,
    stEnty: StockAssignStoreEntity, dcEnty: StockAssignDCEntity, artEnty: StockAssignArticleEntity,
    filter: StockAssignSelectedEntity, changeType: String, canExecute: Boolean): Boolean = {
    var result = false

    try {
      /* Remove this alter */
      log.debug(artEnty.avg + "tid:" + stEnty.tid + " tid_lief:" + stEnty.tid_lief + " stOrdArtId:" + stEnty.stOrdArtId + " ordArtId:" + stkOrderEnty.get.ordArtId)

      val ordersInfo = getNoOfEmptyOrdsExists(con, stEnty.tid, artEnty.projArtId, spEnty.tid_lief)
      /**If No Orders Exists then directly insert new records otherwise need to fill tid_lief in zb_bkz_verteilung for store and article combination*/
      ordersInfo == 0 match {
        case true => insertArtDistRecord(con, pstmtAdd, pstmtUpd,stkOrderEnty, spEnty, stEnty, dcEnty, artEnty, filter, "UPDATE", canExecute)
        case _ => updateStockDistDtls(pstmtUpd, pstmtAdd,stkOrderEnty, spEnty, artEnty, stEnty.tid, dcEnty.moq, con, canExecute, filter)
      }
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("insertArtDistRecord is failed for" + artEnty.avg + "tid:" + stEnty.tid + " tid_lief:" + stEnty.tid_lief + " stOrdArtId:" + stEnty.stOrdArtId + " ordArtId:" + stkOrderEnty.get.ordArtId ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertArtDistRecord is failed for:" + artEnty.avg + "tid:" + stEnty.tid + " tid_lief:" + stEnty.tid_lief + " stOrdArtId:" + stEnty.stOrdArtId + " ordArtId:" + stkOrderEnty.get.ordArtId ,e)
        throw e
      }
    } finally {
      log.debug("insertArtDistRecord for" + stEnty.tid + " and Article:" + artEnty.avg + " status:" + result)
    } //end of try

    result
  } //end of insertLegacyArtDistRecord 

  /** Operation to Update Distribution Details Information Prepared by AUTO  */

  def updateStockDistDtls(pstmt: PreparedStatement,pstmtAdd: PreparedStatement, stkOrderEnty: Option[StockOrderEntity], spEnty: SplitEntity,
    artEnty: StockAssignArticleEntity, strTid: Long, moq: Float, con: Connection, canExecute: Boolean, filter: StockAssignSelectedEntity): Int = {
    var result = 0
    try {
      pstmt.setLong(1, stkOrderEnty.get.tid)
      pstmt.setFloat(2, spEnty.dist1)
      pstmt.setFloat(3, spEnty.dist2)
      pstmt.setFloat(4, spEnty.dist3)
      pstmt.setFloat(5, spEnty.dist4)
      pstmt.setInt(6, 1) //export_nummer need to know about this 0
      pstmt.setString(7, "NEW") //STATUS_EXPORT_STORE status
      pstmt.setString(8, "NEW") //STATUS_EXPORT_MDLS status
      pstmt.setString(9, filter.loggedInUserID)
      pstmt.setInt(10, if (stkOrderEnty.get.isSelected) 1 else 0) //BESTELLUNG_ZUGEORDNET
      pstmt.setLong(11, strTid)
      pstmt.setInt(12, artEnty.projArtId)
      pstmt.setInt(13, spEnty.tid_lief)
      pstmt.addBatch()
      if (canExecute) {
        pstmt.executeBatch()
        pstmtAdd.executeBatch()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("updateStockDistDtls operation is failed for STAS")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateStockDistDtls operation is failed for STAS")
        result = -1
        throw e
      }
    } finally {
      //if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of updateDistDtls

  /**Check if any Orders for article - store combination for Add and Delete Supplier/ Stock orders*/
  def getNoOfEmptyOrdsExists(con: Connection, tid: Long, proArtId: Long, tid_lief: Long): Int = {
    var ordCount = 0
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug("getNoOfOrdersExists" + ordersCheckQry)
      pStmt = con.prepareStatement(ordersCheckQry)
      pStmt.setLong(1, tid)
      pStmt.setLong(2, proArtId)
      pStmt.setLong(3, tid_lief)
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
   * To insert a new record of into ZB_BKZ_VERTEILUNG
   */
  def insertArtDistRecord(con: Connection, pstmt: PreparedStatement, pstmtUPd: PreparedStatement,stkOrderEnty: Option[StockOrderEntity], spEnty: SplitEntity,
    stEnty: StockAssignStoreEntity, dcEnty: StockAssignDCEntity, artEnty: StockAssignArticleEntity,
    filter: StockAssignSelectedEntity, changeType: String, canExecute: Boolean): Boolean = {
    var result = false

    try {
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

  /**
   * To update the remaining quantity of a stock order in ZB_LIEF_BESTELLUNG
   * @return true - if operation is success, false otherwise.
   */
  def updateRemQty(ordEnty: StockOrderEntity, artEnty: StockAssignArticleEntity, con: Connection, logInUser: String): Boolean = {
    var result = false
    //  The distribution should be update to new table with new stock order and ther will no update to old table
    try {
      var pstmt = con.prepareStatement(updateOrdersStmt)
      /* Set the input parameters */
      pstmt.setFloat(1, if(ordEnty.distQty>0) ordEnty.distQty else 0)
      pstmt.setString(2, logInUser)
      pstmt.setTimestamp(3, utilDateToSqlTimestamp())
      pstmt.setInt(4, ordEnty.tid)
      pstmt.setInt(5, artEnty.artNo)
      pstmt.setInt(6, artEnty.varNo)
      pstmt.setInt(7, artEnty.bundleNo)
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
      log.debug(" Params rem.stock: (distqty, tid, artno, var, bundno)" + ordEnty.distQty + ", " + ordEnty.tid + ", " + artEnty.artNo + ", " + artEnty.varNo + ", " + artEnty.bundleNo)

      log.info("Update remaining stock for order no" + ordEnty.ordNo + " and for article:" + artEnty.avg + "new verteilte_menge :" + ordEnty.distQty +" status:" + result)
    } //end of try

    result
  } //end of updateRemQty
  
  
  def checkStoreDistAlreadyExists(tid:Int, tidLief:Int, avg:ArtVarGeb):Boolean={
    var isStoreDistExists = false
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var con: Connection = null
    try{
      /*Get DB connection*/
      con = RootApp.datasource.getConnection()
      pStmt = con.prepareStatement("select * from ZB_BKZ_VERTEILUNG where tid =? and tid_lief in (select tid from ZB_BESTELLUNG where BESTELL_NR=?) and ART_NR=? and VAR=? and GEBI_NR=?")
      pStmt.setInt(1, tid)
      pStmt.setInt(2, tidLief)
      pStmt.setInt(3, avg.artNo)
      pStmt.setInt(4, avg.varNo)
      pStmt.setInt(5, avg.gebNo)
      
      rs = pStmt.executeQuery()
      if (rs.next()) isStoreDistExists = true
      
    }
    catch {
      case sqlE: SQLException => {
        log.error("checkStoreDistAlreadyExists() has failed")
        
      }
      case e: Exception => {
        log.error("checkStoreDistAlreadyExists() has failed")
       
      }
    } finally {
      if (con != null) con.close()
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    isStoreDistExists
    
  } 
  
  
    def getStockOrderDetails(artList: ListBuffer[StockAssignArticleEntity], filter: StockAssignSelectedEntity): ListBuffer[StockAssignStockDetailsEntity] = {
    val con = RootApp.datasource.getConnection()
    val stockOrdList = ListBuffer[StockAssignStockDetailsEntity]()
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    
    try {
      if(con != null)con.setAutoCommit(false)
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      artList.foreach(ele => {
        prstIns.setInt(1, ele.artNo)
        prstIns.setInt(2, ele.varNo)
        prstIns.setInt(3, ele.bundleNo)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())
      val final_QUERY_FOR_STOCK_DETAILS = QUERY_FOR_STOCK_DETAILS + getClause(filter.puar)
      prst = con.prepareStatement(final_QUERY_FOR_STOCK_DETAILS)
      log.debug("query to fetch stock order of an article " + final_QUERY_FOR_STOCK_DETAILS)
      prst.setDate(1, DateUtil.toSqlDate(filter.deliveryDaySID))
      prst.setString(2, RootAppConstants.STOC_TYP)
      prst.setString(3, RootAppConstants.STATUS_EXP)
     // prst.setString(4, RootAppConstants.STATUS_CLO)
      rs = prst.executeQuery()

      while (rs.next) {
        var phyQty: Option[Float] = Option(rs.getFloat("PhyQty"))
        if (rs.wasNull()) { phyQty = None }

        val entity = new StockAssignStockDetailsEntity(rs.getInt("artNr"),
          rs.getInt("varNr"),
          rs.getInt("gebiNr"),
          rs.getInt("dcNr"),
          //rs.getInt("vlHLfd"), //QC19351: removed NNBP fetching from stock details screen
          rs.getInt("vorblestArtId"),
          (Option(rs.getInt("TID")).getOrElse(0)),
          (Option(rs.getInt("OrderNo")).getOrElse(0)),
          (Option(rs.getDate("DeliveryDay")).getOrElse(new Date("11/11/1999"))),
          (Option(rs.getString("SuppName")).getOrElse("")),
          (Option(rs.getInt("SuppNo")).getOrElse(0)),
          (Option(rs.getFloat("OrdQty")).getOrElse(0)),
          (Option(rs.getFloat("UFMPrice")).getOrElse(0)),
          phyQty,
          0f,
          (Option(rs.getFloat("distQty")).getOrElse(0)),
          0f,
          //(Option(rs.getFloat("nnek_eur")).getOrElse(0)), //QC19351: removed NNBP fetching from stock details screen
          rs.getInt("ordArtId"),
          true)
        stockOrdList.+=(entity)
      }
      if(con != null)con.commit()

      //jdbcTemplate.queryAndMap(QUERY_FOR_STOCK_DETAILS, searchCriteria.toSeq, argTypes)(stockOrderStockDetailsMapping).toList

    } catch {
      case ex: Exception => log.error("getStockOrderDetails failed", ex)
    }finally{
      if(con != null) con.close
       if(prst != null)prst.close()
      if(prstIns != null)prstIns.close()
    }
    stockOrdList
  }


  /**
   * Query to insert a new STAS order record in zb_bestellung.
   */
  def getInsertSTASQuery(parent: StockAssignArticleEntity): String = {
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
        ,'STAS'     --  BESTELL_TYP                                                         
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
        ,?	        --  HIER_LFD_VL     8                                                   
        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
        ,null       --  LIEFER_DAT_NAECHST                                                 
        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
        ,null       --  FAX_STATUS                                                         
        ,null       --  KOMMENTAR                                                          
        ,?          --  ERST_PERS_NR  9                                                        
        ,?          --  ERST_DAT      10                                                       
        ,?          --  AEND_PERS_NR  11                                                       
        ,?          --  LETZ_AEND_DAT 12 
		,?)			--  PROJEKT_XD_ID 13 
"""
    insertPredQuery
  } //end of getInsertSTASQuery

 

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
    ,? 		-- LETZ_AEND_DAT  34                                   
    ,?    -- PROJEKTARTIKEL_XD_ID 35                                   
    ,?   --BESTELLUNG_ZUGEORDNET 36
    )
"""
    insertDistQuery
  } //end of getInsertDistributeQuery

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
      log.debug("For a given project xd id:" + projXdId + " The PROJEKT_VL_XD_ID is:" + result)
      if (con != null) con.close()
    } //end of try

    result
  } //end of SLID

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
   * To get the tid from zb_bestellung for Type 'STAS'
   */
  def getDistributionTid(stEnty: StockAssignStoreEntity, filter: StockAssignSelectedEntity, con: Connection): Int = {
    var result: Int = -1

    try {
      val pstmt = con.prepareStatement(sqlToGetDistributionTid)
      pstmt.setString(1, RootAppConstants.STAS_TYP)
      pstmt.setDate(2, DateUtil.toSqlDate(filter.orderDay))
      pstmt.setDate(3, DateUtil.toSqlDate(DateUtil.getDate(filter.deliveryDaySID)))
      pstmt.setInt(4, filter.projetVlXdId)
      pstmt.setInt(5, stEnty.dcNumber)
      pstmt.setInt(6, stEnty.hier_lfd)
      /* UFM-527 SDCORP-197475 --Verteilung 381193 */
      /* To set the cutoff time */
            if (filter.cutOffTime != null && (filter.cutOffTime.trim().equals("1") || filter.cutOffTime.trim().equals("2"))) {
              pstmt.setInt(7, filter.cutOffTime.trim().toInt)
            } else {
              pstmt.setInt(7, 1)
            }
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
   * To get TID from zb_lief_bestellung
   */
  def getRightTableTid(orderNo: Int, articleEnty: StockAssignArticleEntity, con: Connection): Int = {
    var result: Int = -1
    try {
      val pstmt = con.prepareStatement(sqlToGetRightTableTid)
      pstmt.setString(1, RootAppConstants.STOC_TYP)
      pstmt.setString(2, RootAppConstants.STATUS_EXP)
      pstmt.setInt(3, orderNo)
      pstmt.setInt(4, articleEnty.artNo)
      pstmt.setInt(5, articleEnty.varNo)
      pstmt.setInt(6, articleEnty.bundleNo)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("tid")
      } //end of while			

      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getRightTableTid is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getRightTableTid is failed:" ,e)
        throw e
      }
    } finally {
      log.debug("For a given order No" + orderNo + " and a for article:" + articleEnty.avg + " the TID is:" + result)
    } //end of try

    result
  } //end of SLID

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
  
  /*get where condition*/
  def getClause(puar: Int): StringBuffer = {
  var queryString = new StringBuffer()
  RootApp.considerOnlyGRE(puar) match {
    case true => queryString.append("and zlb.artikel_status ='GRE' order by zb.LIEFER_DAT, zb.BESTELL_NR")
    case false => queryString.append("and (zlb.artikel_status is null or zlb.artikel_status != 'CLO') order by zb.LIEFER_DAT, zb.BESTELL_NR ")
  }
  queryString
}// end of getClause


  val updateOrdersStmt = """
     	UPDATE zb_lief_bestellung SET verteilte_menge = ?, AEND_PERS_NR = ?, letz_aend_dat = ? 
  		WHERE tid = ? and art_nr = ? and var = ? and gebi_nr = ?
   """

  /* Query to get the TID of ZB_T_TEMP_PARAMETER table*/
  var newTIDQuery = "SELECT TID_SEQ.NEXTVAL as req_seq FROM dual"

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
 and zb.ERSTE_ZWEITE_LIEF_KZ =?
"""

  /* SQL to get the  zb_lief_bestellung TID 
   * zb.bestell_dat, zb.liefer_dat, zb.lief_nr, zb.lager_lief_nr, zbl.tid tidLief */
  var sqlToGetRightTableTid = """
select zb.tid
from zb_bestellung zb, zb_lief_bestellung zbl                                              
where zb.tid=zbl.tid                                                                       
 and zb.bestell_typ = ?  
 and zb.bestell_status = ?                                                                
 and zbl.bestell_nr = ?                                                               
 and zbl.art_nr = ?                                                                     
 and zbl.var = ?                                                                            
 and zbl.gebi_nr = ? 
"""

  /* Query to get the sales line id by giving the sales line number */
  val sqlToFetchProjVlXdId = """
select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
		where b.PROJEKT_XD_ID = ?
		and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
		and b.status = ? 
"""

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

  /* Query to get the all new article records to show it in add article dialog */
  var newAticleListQuery = """
     SELECT distinct zpax.art_nr art_nr, zpax.var var_nr, zpax.gebi_nr gebi_nr
        FROM zb_projektartikel_xd zpax, zb_bestellung zb, zb_bkz_verteilung zbv 
        WHERE zpax.art_nr = zbv.art_nr
          AND zpax.var = zbv.var
          AND zpax.gebi_nr = zbv.gebi_nr
          AND zb.tid = zbv.tid
          AND zpax.PROJEKT_XD_ID = ?
          AND zb.BESTELL_DAT = trunc( ? )
          AND zb.liefer_dat = trunc( ? )
          AND zb.BESTELL_TYP = ?
          AND zb.BESTELL_DAT BETWEEN zpax.gueltig_ab and zpax.gueltig_bis
          order by zpax.art_nr, zpax.var, zpax.gebi_nr
           
"""

  /* Query MarktBestellXD from new tables*/
  val qryNewMarktBestellXD =
    """
    select tid
	 , markt_bestell_xd_id
	 , markt_best_dat_status_xd_id
	 , hier_lfd
	 , lager_lief_nr
   from zb_bestellung zb, zb_projekte_vl_xd zpvx, zb_projekte_xd zpx where 1=1
	 and bestell_typ=?
	 and erste_zweite_lief_kz=?
	 and bestell_dat = trunc(?)
	 and liefer_dat = trunc(?)
   and zb.projekt_vl_xd_id = zpvx.projekt_vl_xd_id
   and zpvx.projekt_xd_id=zpx.projekt_xd_id
   and zpx.projekt_xd_id=?    
 """

  //Modified the query to consider the DC of stock order for IM20743079
  val newQryMissingOrderRefs =
    """
  select  /*RESULT_CACHE*/  ordNr, stOrdArtId, stocOrdArtId, dcNr, stHLfd, ordQty, recQty, distQty from 
  (select /*RESULT_CACHE*/ 
    zlb.bestell_nr ordNr
    , zlb.vorbest_art_xd_id stocOrdArtId 
    , zlb.bestell_menge ordQty
    , zlb.liefer_menge recQty
    , zlb.verteilte_menge distQty
    , zlb.projektartikel_xd_id projArtId
    , zb_stock.lager_lief_nr stockdc
  from 
  zb_lief_bestellung zlb,
  zb_bestellung zb_stock, 
  zb_projektartikel_xd zpx,
  zb_projekt_art_vl_xd zpavx
  where 1=1
  and zlb.projektartikel_xd_id=zpx.projektartikel_xd_id
  and zlb.art_nr=zpx.art_nr
  and zlb.var=zpx.var
  and zlb.gebi_nr=zpx.gebi_nr
  and zpx.projektartikel_xd_id=zpavx.projektartikel_xd_id
  and zb_stock.tid=zlb.tid
  and zpx.projekt_xd_id=? --projId
  and trunc(?) between zpx.gueltig_ab and zpx.gueltig_bis
  and trunc(?) between zpavx.gueltig_ab and zpavx.gueltig_bis
   and zb_stock.bestell_typ=?
   and zb_stock.bestell_status=?
   and (UPPER(zlb.artikel_status) != ? OR zlb.artikel_status IS NULL)
   and zb_stock.liefer_dat <= trunc(?)
  and zlb.tid not in (
   select nvl(tid_lief,0) from zb_bkz_verteilung zbv, zb_bestellung zb_pred
   where 1=1
  and zbv.projektartikel_xd_id=zlb.projektartikel_xd_id
  and zbv.art_nr=zlb.art_nr
  and zbv.var=zlb.var
  and zbv.gebi_nr=zlb.gebi_nr
  and zb_pred.bestell_dat=trunc(?)
  and zb_pred.liefer_dat=trunc(?)
  and zb_pred.erste_zweite_lief_kz=?
  and zb_pred.bestell_typ=?
  and zbv.tid=zb_pred.tid
  ) ) a,
  (select /*RESULT_CACHE*/ distinct zbv.markt_bestell_art_xd_id stOrdArtId
   ,zb_pred.lager_lief_nr dcNr
   , zb_pred.hier_lfd stHLfd
   , zbv.projektartikel_xd_id projArtId
   , zbv.art_nr artNr
   , zbv.var varNr
   , zbv.gebi_nr gebiNr
   from zb_bkz_verteilung zbv, zb_bestellung zb_pred
   where zbv.tid=zb_pred.tid
   and zb_pred.bestell_dat=trunc(?)
   and zb_pred.liefer_dat=trunc(?)
   and zb_pred.erste_zweite_lief_kz=?
   and zb_pred.bestell_typ=?
    ) b
  where a.projArtId=b.projArtId
  and a.stockdc=b.dcnr
  """

  val articleClause = " and artNr=? and varNr=? and gebiNr=?"

  val ordersCheckQry = """ select count(*) no_OfRec from zb_bkz_verteilung where tid = ? and projektartikel_xd_id = ? and  (tid_lief = ? OR tid_lief is null) """

  val updateOrdDistQry = """ update zb_bkz_verteilung
									set tid_lief= ?, --TID_LIEF seqid from ZB_bestellung
									akt_menge_1 = ?,	-- akt_menge_1
									akt_menge_2 = ?,	-- akt_menge_2
									akt_menge_3 = ?,	-- akt_menge_3
									akt_menge_4 = ?,	-- akt_menge_4
									export_nummer = ?,	--export_nummer 1
									status_export_store = ?,	--status_export_store NEW
									status_export_mdls = ?,	--status_export_mdls NEW
									aend_pers_nr = ?, 	  -- last modified person 
									letz_aend_dat = sysdate, --LastModifieddate
		  							BESTELLUNG_ZUGEORDNET= ?
    								where tid = ? -- Store TID seqid
									and projektartikel_xd_id = ? -- project art id 
  									and (tid_lief = ? OR tid_lief is null) --update tid_lief null record
    								and rownum < 2  """
  
   /* Query to get the stock details of a DC */
  val QUERY_FOR_STOCK_DETAILS = """
                select
                zlb.art_nr as artNr
                ,zlb.var as varNr
                ,zlb.gebi_nr as gebiNr
                ,zb.lager_lief_nr as dcNr
                ,zlb.vorbest_art_xd_id vorblestArtId  
                ,zb.tid          as "TID"
                ,zb.BESTELL_NR       as "OrderNo"
                ,zb.LIEFER_DAT       as "DeliveryDay"
                ,'supplier'       as "SuppName"
                ,zb.LIEF_NR          as "SuppNo" 
                ,zlb.BESTELL_MENGE   as "OrdQty"
                ,zlb.EK_PREIS_EUR    as "UFMPrice"
                ,zlb.LIEFER_MENGE    as "PhyQty"
                ,zlb.VERTEILTE_MENGE as "distQty"
                , zlb.VORBEST_ART_XD_ID ordArtId  
                from  zb_bestellung           zb 
                     ,zb_lief_bestellung      zlb
                     ,ZB_TEMP_ARTVARGEBI avg 
                where 1=1 
                   and zb.tid            =  zlb.tid
                  and zb.liefer_dat     <= trunc(?)
                  and zlb.art_NR        = avg.art_nr
                  and zlb.var           = avg.var
                  and zlb.gebi_nr       = avg.gebi_nr
                  --and zb.lager_lief_nr  = ?
                  and zb.BESTELL_TYP    =  ?
                  and zb.bestell_status =  ?
                 -- and (zlb.artikel_status is null or zlb.artikel_status != ?)  
                 -- order by zb.LIEFER_DAT, zb.BESTELL_NR 
"""

/*To get STOC_FULLTEXT status */
  def getsortFullText(artNr:Int,varNr:Int,filter: StockAssignSelectedEntity): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      getsortTextFull(filter.puar.toInt)
      getLangProcTemp(filter.puar.toInt)
      if(getsortTextFull(filter.puar.toInt)!="" && getLangProcTemp(filter.puar.toInt) != ""){
      var sortFullTextQueryforStoc="SELECT "+getsortTextFull(filter.puar.toInt)+" FROM ma_hier_var_prs_txt_dat WHERE "+getLangProcTemp(filter.puar.toInt)+sortFullTextQuery
      pstmt = con.prepareStatement(sortFullTextQueryforStoc)
      pstmt.setInt(1,artNr)
      pstmt.setInt(2,varNr)
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getString(1)
      }
      if(rs !=null) rs.close()
    }
    }catch {
      case sqlE: SQLException => {
        log.error("getsortFullTextCheck() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getsortFullTextCheck() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of STOC_FULLTEXT
  
  var fullsorttext=""
   var processtemplan=""
  
   /*To get text fields required to display full sort text  */
  def getsortTextFull(puar:Int): String = {
      var fulltextStr=RootApp.sortFullTextCheck(puar)
      var finaltext=""
      if(fulltextStr!=null){
      var splitArray=fulltextStr.split("-")
      if(splitArray.length!=0){
      for(i<-3 until splitArray.length){
        if(i<splitArray.length-1){
         finaltext+=" nvl(text_feld"+splitArray(i)+", 'n.a') || ',' || "
        }
        else{
          finaltext+="nvl(text_feld"+ splitArray(i) +", 'n.a') "
        }
      }
         
      }
      fullsorttext=finaltext
      }
      
       finaltext
      
  } // end of the method
  
   
  /*To get language,process,template to display sort text  */
  def getLangProcTemp(puar:Int): String = {
     
      var fulltextStr=RootApp.sortFullTextCheck(puar)
      var finaltext=""
      if(fulltextStr!=null){
      var splitArray=fulltextStr.split("-")
      var language=""
      var process=0
      var template=0
      
      if(splitArray.length!=0 && splitArray.length>=2 ){
          language = splitArray(0)
          process =  splitArray(1).toInt
          template = splitArray(2).toInt
      }
        
          finaltext+=" prozess ="+process+" AND template_nr ="+template+" AND sprach_kz ='"+language.toUpperCase()+"' "
        
        
       processtemplan=finaltext
      }
       finaltext
      
  } // end of the method
 
 
  val sortFullTextQuery=""" 
    
    AND trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis
    AND ( art_nr, var ) IN (
        SELECT
            art_nr, var
        FROM
            zb_projektartikel_xd
        WHERE
            trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis
    )
    and art_nr in ( ?) 
    and var in ( ?)
    """

}//end of class