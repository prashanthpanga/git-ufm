package net.metrosystems.ufm.common.webservice.OBU

import java.sql.Connection
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.JavaConversions.asJavaList
import java.sql.SQLException
import scala.collection.mutable.ListBuffer
import java.sql.PreparedStatement
import java.sql.ResultSet
import scala.collection.mutable.HashMap
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.webservice.vto.CheckValidDate
import java.text.SimpleDateFormat

class OBUServiceGlue {
  val distTyp: String = RootAppConstants.PRED_TYP;
   val intiStatus: String = RootAppConstants.STATUS_INITIAL;

  /* Articles wish update and return of all articles back to service calling */
  def getResponse4ArtUpdate(artListToUpdate: List[OBUServiceArtEntity]): OBUResponseEnty = {
    val responseEnty = new OBUResponseEnty()
    val updateArtList = ListBuffer[OBUServiceArtEntity]()
    val responseArtList = ListBuffer[OBUServiceResEntity]()
      try {
        val responseArtList = upateWishToArticles(artListToUpdate)
        if (responseArtList.filter(_.getMatch.equalsIgnoreCase("true")).size > 0) {
          responseEnty.setArtList(asJavaList(responseArtList))
          responseEnty.setStatusMessage(RootAppConstants.OBCWS_QTY_UPD_SUCCESSFULLY)
        } else {
          responseEnty.setArtList(asJavaList(responseArtList))
          responseEnty.setStatusMessage(RootAppConstants.OBCWS_NO_ARTICLES_UPDATED)
        }
      } catch {
        case e: Exception => {
          responseEnty.setStatusMessage(RootAppConstants.WS_STATUS_FAIL)
          responseEnty.setArtList(asJavaList(responseArtList))
        }
      }
   responseEnty
  }
  
  /* Sales info updation call */
   def getResponse4SalesUpdate(artListToUpdate: List[OBUSalesReqArtEntity]): OBUSalesResponseEnty = {
    val responseEnty = new OBUSalesResponseEnty()
    val responseArtList = ListBuffer[OBUSalesResArtEntity]()
     try {
        val responseArtList = upateOBUSalesInfo(artListToUpdate)
        if (responseArtList.filter(_.getMatch.equalsIgnoreCase("true")).size > 0) {
          responseEnty.setArtList(asJavaList(responseArtList))
          responseEnty.setStatusMessage(RootAppConstants.OBCWS_SALESINFO_UPD_SUCCESSFULLY)
        } else {
          responseEnty.setArtList(asJavaList(responseArtList))
          responseEnty.setStatusMessage(RootAppConstants.OBCWS_SALESINFO_NO_ARTICLES_UPDATED)
        }
      } catch {
        case e: Exception => {
          responseEnty.setStatusMessage(RootAppConstants.WS_STATUS_FAIL)
          responseEnty.setArtList(asJavaList(responseArtList))
         }
      }
      
   responseEnty
  }
   
   
   
   def getResponse4ArtFinalUpdate(artListToUpdate: List[OBUServiceArtEntity]): OBUResponseEnty = {
    val responseEnty = new OBUResponseEnty()
    val updateArtList = ListBuffer[OBUServiceArtEntity]()
    val totalResponseArtList = ListBuffer[OBUServiceResEntity]()
      try {
        val responseArtList = getWishAllocationToArticles(artListToUpdate)
        val responsePredArtList = getWishAllocationToArticlesForPred(artListToUpdate)
        val totalResponseArtList = responseArtList.++=(responsePredArtList)
        if (totalResponseArtList.filter(_.getMatch.equalsIgnoreCase("true")).size > 0) {
          responseEnty.setArtList(asJavaList(totalResponseArtList))
          responseEnty.setStatusMessage(RootAppConstants.OBCWS_ARTICLES_MATCHED_FINALUPDATE)
        } else {
          responseEnty.setArtList(asJavaList(totalResponseArtList))
          responseEnty.setStatusMessage(RootAppConstants.OBCWS_NO_ARTICLES_MATCHED_FINALUPDATE)
        }
      } catch {
        case e: Exception => {
          responseEnty.setStatusMessage(RootAppConstants.WS_STATUS_FAIL)
          responseEnty.setArtList(asJavaList(totalResponseArtList))
        }
      }
   responseEnty
  }

  def exportProjectDetails(): ListBuffer[OBUProjEntity] = {
    val con = RootApp.datasource.getConnection()
    var projExportEntityList = new ListBuffer[OBUProjEntity]
    var exportProjEnty: OBUProjEntity = null
    var pStmt: PreparedStatement = null
    var proMap = new HashMap[(Long, Date, Date, Int), OBUProjEntity]()
    try {
      pStmt = con.prepareStatement(wsExportQry)
      val rs = pStmt.executeQuery()
      while (rs.next()) {
        val proId = rs.getLong("proId")
        val ordDate = rs.getDate("ordDate")
        val delDay1 = rs.getDate("delDate1")
        val delDay2 = rs.getDate("delDate2")
        val AUTOEXP_PORT1_STATUS = rs.getInt("AUTOEXP_PORT1_STATUS")
        val AUTOEXP_PORT2_STATUS = rs.getInt("AUTOEXP_PORT2_STATUS")
        val port1 = if (rs.getString("port1") != null) rs.getString("port1") else rs.getString("puarport1")
        val port2 = if (rs.getString("port2") != null) rs.getString("port2") else rs.getString("puarport2")
        if (rs.getDate("delDate1") != null && !proMap.contains((proId, ordDate, delDay1, 1))) {
          exportProjEnty = OBUProjEntity(true, rs.getString("proId"), rs.getString("proName"), 1,
            rs.getInt("puar"), rs.getInt("slHierNo"), RootApp.vl, rs.getDate("ordDate"), rs.getDate("delDate1"),
            null, "BBXD", "NOTIFY_MODE", "SUPPLIER_ASSIGNMENT_VIEW", false, false, null, AUTOEXP_PORT1_STATUS, port1, rs.getBoolean("isAutoExport"), rs.getInt("proType"), rs.getBoolean("PushThrough"))
          proMap.+=((proId, ordDate, delDay1, 1) -> exportProjEnty) //doubt
        }
        if (rs.getDate("delDate2") != null && !proMap.contains((proId, ordDate, delDay2, 2))) {
          exportProjEnty = OBUProjEntity(true, rs.getString("proId"), rs.getString("proName"), 2,
            rs.getInt("puar"), rs.getInt("slHierNo"), RootApp.vl, rs.getDate("ordDate"),
            rs.getDate("delDate2"), null, "BBXD", "NOTIFY_MODE", "SUPPLIER_ASSIGNMENT_VIEW", false, false, null, AUTOEXP_PORT2_STATUS, port2, rs.getBoolean("isAutoExport"), rs.getInt("proType"), rs.getBoolean("PushThrough"))
          proMap.+=((proId, ordDate, delDay2, 2) -> exportProjEnty)
        }
      }
      projExportEntityList.++=(proMap.values)
    } catch {
      case e: Exception => log.error("Error at exportProjectDetails() ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    projExportEntityList
  }

  def getAllArticlesForExp(projList: ListBuffer[OBUProjEntity],finalUpdate:Boolean= false): ListBuffer[OBUServiceArtEntity] = {
    var con: Connection = null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var allArticlesExportlist = new ListBuffer[OBUServiceArtEntity]()
    var exportProjEnty: OBUServiceArtEntity = null
    var proMap=new HashMap[(Int, Int, Int, Int), OBUServiceArtEntity]()
    try {
      con = RootApp.datasource.getConnection()
      val allArticlesForExportQuery = { 
       if(!finalUpdate) allArticlesForExport+"and v.STATUS_EXPORT_MDLS = 'NEW' and v.soll_menge_1 > 0"
       else allArticlesForExport+ "and b.ERSTE_ZWEITE_LIEF_KZ= ? "+unionallArticlesForExport+ "and b.ERSTE_ZWEITE_LIEF_KZ= ? " +unionBC2allArticlesForExport}
      pstmt = con.prepareStatement(allArticlesForExportQuery)
      projList.foreach(ele => {
        pstmt.setDate(1, DateUtil.toSqlDateSync(ele.ordDate))
        pstmt.setDate(2, DateUtil.toSqlDateSync(ele.delDate))
        pstmt.setInt(3, ele.proId.toInt)
        if(finalUpdate){
        pstmt.setInt(4, ele.cutOff)
        pstmt.setDate(5, DateUtil.toSqlDateSync(ele.ordDate))
        pstmt.setDate(6, DateUtil.toSqlDateSync(ele.delDate))
        pstmt.setInt(7, ele.proId.toInt)
        pstmt.setInt(8, ele.cutOff)
        pstmt.setInt(9, ele.proId.toInt)}
        rs = pstmt.executeQuery()
        if(finalUpdate){
        while (rs.next()) {
          val artNr=rs.getInt("art_nr")
          val varNo=rs.getInt("var")
          val gebi=rs.getInt("gebi_nr")
          val store=rs.getInt("hier_lfd")
          val key=(artNr,varNo,gebi,store)
          if(!proMap.contains(key)){
          allArticlesExportlist += (new OBUServiceArtEntity(rs.getLong("sorNum"),rs.getInt("tid"),
            rs.getInt("art_nr"),
            rs.getInt("var"),
            rs.getInt("gebi_nr"),
            DateUtil.formatDate(rs.getDate("bestell_dat")),
            DateUtil.formatDate(ele.delDate),
            rs.getInt("hier_lfd"),
            rs.getInt("soll_menge"),
            rs.getInt("LAGER_LIEF_NR")
            ))
             proMap.+=((artNr,varNo,gebi,store)->exportProjEnty)
          }
          }}
         if(!finalUpdate){
           while (rs.next()) {
              allArticlesExportlist += (new OBUServiceArtEntity(rs.getLong("sorNum"),rs.getInt("tid"),
            rs.getInt("art_nr"),
            rs.getInt("var"),
            rs.getInt("gebi_nr"),
            DateUtil.formatDate(rs.getDate("bestell_dat")),
            DateUtil.formatDate(rs.getDate("liefer_dat")),
            rs.getInt("hier_lfd"),
            rs.getInt("soll_menge"),
            rs.getInt("LAGER_LIEF_NR")
            ))
           }}

      })
    } catch {
      case sqlE: SQLException => {
        log.error("getAllArticlesForExp failed due to ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getAllArticlesForExp failed")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    allArticlesExportlist
  }
  
  
  def filterQuery(storeID :String=null, projectId :String=null)={
    var filterQuery =""
    if(storeID != null) filterQuery = " and sales.hier_lfd =?"
    if(projectId != null) filterQuery = filterQuery + " and p.projekt_xd_id =?"
    
    filterQuery
  }
  
  /** sales info update process.. get articles sales info from sk to update in CZ*/
   def getAllArtsForSalesInfoUpdate(storeID :String=null, projectId :String=null): ListBuffer[OBUSalesReqArtEntity] = {
    var con: Connection = null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var allArtsForSalesInfoUpdate = new ListBuffer[OBUSalesReqArtEntity]()
    try {
      con = RootApp.datasource.getConnection()
      val allArtsForSalesUpdateQuery = allArtsForSalesUpdate + filterQuery(storeID,projectId)
      pstmt = con.prepareStatement(allArtsForSalesUpdateQuery )
      if(storeID != null) pstmt.setInt(1, storeID.toInt)
      if(projectId != null) pstmt.setLong(1, projectId.toLong)
      rs = pstmt.executeQuery()
        while (rs.next()) {
          allArtsForSalesInfoUpdate += (new OBUSalesReqArtEntity(rs.getInt("ART_NR"),rs.getInt("VAR"),
            rs.getInt("GEBI_NR"),
            rs.getInt("hier_lfd"),
            rs.getFloat("promo_sales").toString(),
            rs.getFloat("std_sales").toString(),
            rs.getFloat("menge_stk").toString()))
        }

      
    } catch {
      case sqlE: SQLException => {
        log.error("getAllArticlesForExp failed due to ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getAllArticlesForExp failed")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    allArtsForSalesInfoUpdate
  }

  def upateWishToArticles(artListToUpdate: List[OBUServiceArtEntity]): ListBuffer[OBUServiceResEntity] = {
    var con: Connection = null
    var pstmt: PreparedStatement = null
    var uptPstmt: PreparedStatement = null
    var rs: ResultSet = null
    var allArticlesExportlist = new ListBuffer[OBUServiceResEntity]()
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(getArtForUpdate)
      //log.debug(intraDeldayQuery+"Query for IntraDay Entities")
      artListToUpdate.foreach(ele => {
        var isExists = false
        pstmt.setDate(1, DateUtil.toSqlDateSync(ele.getOrderDate))
        pstmt.setDate(2, DateUtil.toSqlDateSync(ele.getDeliveryDate))
        pstmt.setInt(3, ele.getStoreId)
        pstmt.setInt(4, ele.getArtNumber)
        pstmt.setInt(5, ele.getVar)
        pstmt.setInt(6, ele.getBundle)

        rs = pstmt.executeQuery()
        while (rs.next()) {
          isExists = true
          val artupdate = new OBUServiceResEntity(ele.getSaleOrdNum,
            rs.getInt("tid"),
            rs.getInt("art_nr"),
            rs.getInt("var"),
            rs.getInt("gebi_nr"),
            rs.getInt("hier_lfd"),
            "true",
            rs.getInt("soll_menge"),
            ele.getTid,
            rs.getString("bestell_typ"),ele.getDeliveryDate)
            artupdate.setWish(ele.getWish)
          allArticlesExportlist += (artupdate)
        }
        if (!isExists) {
          //log.info("Article is not existing in the CZ -->" + ele.getArtNumber + "" + ele.getVar + " " + ele.getBundle + "store Id" +ele.getStoreId +"DElivery date" +ele.getDeliveryDate)
          val artupdate = new OBUServiceResEntity(0,
            -1,
            ele.getArtNumber,
            ele.getVar,
            ele.getBundle,
            ele.getStoreId,
            "false",
            ele.getWish,
            -1,
            "",ele.getDeliveryDate)
          allArticlesExportlist += (artupdate)
        }
      })
      /* updating wish to the target country matched Articles */
      uptPstmt = con.prepareStatement(updateQtyForArt)
      allArticlesExportlist.filter(_.getMatch.equalsIgnoreCase("true")) foreach (uptele => {        
        uptPstmt.setInt(1, uptele.getWish)
       // uptPstmt.setLong(2, uptele.getSaleOrdNum)
        uptPstmt.setString(2, "OBUSERVICE")
        uptPstmt.setLong(3, uptele.getTid)
        uptPstmt.setLong(4, uptele.getArtNumber)
        uptPstmt.setLong(5, uptele.getVar)  
         uptPstmt.setLong(6, uptele.getBundle)
        uptPstmt.executeUpdate()

      })

    } catch {
      case sqlE: SQLException => {
        log.error("upateWishToArticles failed due to ",sqlE )
        throw sqlE
      }
      case e: Throwable => {
        log.error("upateWishToArticles failed", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
      if (uptPstmt != null) uptPstmt.close()
    }
    allArticlesExportlist
  }
  
 
  def getWishAllocationToArticles(artListToUpdate: List[OBUServiceArtEntity]): ListBuffer[OBUServiceResEntity] = {
    var con: Connection = null
    var pstmt: PreparedStatement = null
    var uptPstmt: PreparedStatement = null
    var rs: ResultSet = null
    var allArticlesExportlist = new ListBuffer[OBUServiceResEntity]()
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(getArtAllocatedQtyFinalUpdateQuery)
      //log.debug(intraDeldayQuery+"Query for IntraDay Entities")
      artListToUpdate.foreach(ele => {
        var isExists = false
        pstmt.setDate(1, DateUtil.toSqlDateSync(ele.getOrderDate))
        pstmt.setDate(2, DateUtil.toSqlDateSync(ele.getDeliveryDate))
        pstmt.setInt(3, ele.getStoreId)
        pstmt.setInt(4, ele.getArtNumber)
        pstmt.setInt(5, ele.getVar)
        pstmt.setInt(6, ele.getBundle)

        rs = pstmt.executeQuery()

        while(rs.next()) {
          isExists = true
          val artupdate = new OBUServiceResEntity(rs.getLong("sorNum"),
            rs.getInt("tid"),
            rs.getInt("art_nr"),
            rs.getInt("var"),
            rs.getInt("gebi_nr"),
            rs.getInt("hier_lfd"),
            "true",
            rs.getInt("akt_menge"),
            ele.getTid,
            rs.getString("bestell_typ"),ele.getDeliveryDate)
          allArticlesExportlist += (artupdate)
        }
        if (!isExists) {
       //log.info("Article is not existing in the CZ -->" + ele.getArtNumber + "" + ele.getVar + " " + ele.getBundle+"store Id" +ele.getStoreId +"DElivery date" +ele.getDeliveryDate)
          val artupdate = new OBUServiceResEntity(0,
            -1,
            ele.getArtNumber,
            ele.getVar,
            ele.getBundle,
            ele.getStoreId,
            "false",
            ele.getWish,
            -1,
            "",ele.getDeliveryDate)
          allArticlesExportlist += (artupdate)

        }
      })

    } catch {
      case sqlE: SQLException => {
        log.error("getWishAllocationToArticles failed due to ",sqlE )
        throw sqlE
      }
      case e: Throwable => {
        log.error("getWishAllocationToArticles failed", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
      if (uptPstmt != null) uptPstmt.close()
    }
    allArticlesExportlist
  }
  
  def getWishAllocationToArticlesForPred(artListToUpdate: List[OBUServiceArtEntity]): ListBuffer[OBUServiceResEntity] = {
    var con: Connection = null
    var pstmt: PreparedStatement = null
    var uptPstmt: PreparedStatement = null
    var rs: ResultSet = null
    var allArticlesExportlist = new ListBuffer[OBUServiceResEntity]()
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(getArtAllocatedQtyFinalUpdateQueryForPred)
      //log.debug(intraDeldayQuery+"Query for IntraDay Entities")
      artListToUpdate.foreach(ele => {
        var isExists = false
        pstmt.setDate(1, DateUtil.toSqlDateSync(ele.getOrderDate))
        pstmt.setInt(2, ele.getStoreId)
        pstmt.setInt(3, ele.getArtNumber)
        pstmt.setInt(4, ele.getVar)
        pstmt.setInt(5, ele.getBundle)

        rs = pstmt.executeQuery()

        while(rs.next()) {
          isExists = true
          val artupdate = new OBUServiceResEntity(rs.getLong("sorNum"),
            rs.getInt("tid"),
            rs.getInt("art_nr"),
            rs.getInt("var"),
            rs.getInt("gebi_nr"),
            rs.getInt("hier_lfd"),
            "true",
            rs.getInt("akt_menge"),
            ele.getTid,
            rs.getString("bestell_typ"),rs.getString("liefer_dat"))
          allArticlesExportlist += (artupdate)
        }
        if (!isExists) {
       //log.info("Article is not existing in the CZ -->" + ele.getArtNumber + "" + ele.getVar + " " + ele.getBundle+"store Id" +ele.getStoreId +"DElivery date" +ele.getDeliveryDate)
          val artupdate = new OBUServiceResEntity(0,
            -1,
            ele.getArtNumber,
            ele.getVar,
            ele.getBundle,
            ele.getStoreId,
            "false",
            ele.getWish,
            -1,
            "",ele.getDeliveryDate)
          allArticlesExportlist += (artupdate)

        }
      })

    } catch {
      case sqlE: SQLException => {
        log.error("getWishAllocationToArticles failed due to ",sqlE )
        throw sqlE
      }
      case e: Throwable => {
        log.error("getWishAllocationToArticles failed", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
      if (uptPstmt != null) uptPstmt.close()
    }
    allArticlesExportlist
  }
  
   def upateOBUSalesInfo(artListToUpdate: List[OBUSalesReqArtEntity]): ListBuffer[OBUSalesResArtEntity] = {
    var con: Connection = null
    var pstmt: PreparedStatement = null
    var uptPstmt: PreparedStatement = null
    var insPstmt: PreparedStatement = null
    var rs: ResultSet = null
    var salesUpdateOrInsertArtlist = new ListBuffer[OBUSalesResArtEntity]()
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(getArtForSalesInfoUpdate)
      //log.debug(intraDeldayQuery+"Query for IntraDay Entities")
      artListToUpdate.foreach(ele => {
        var isExists = false        
        pstmt.setInt(1, ele.getArtNumber)
        pstmt.setInt(2, ele.getVar)
        pstmt.setInt(3, ele.getBundle)
        pstmt.setInt(4, ele.getStoreId)

        rs = pstmt.executeQuery()
        while (rs.next()) {
          isExists = true
          val artupdate = new OBUSalesResArtEntity(rs.getInt("art_nr"),
            rs.getInt("var"),
            rs.getInt("gebi_nr"),
            rs.getInt("hier_lfd"),
            "true",
            ele.getPromo_sales,
            ele.getStd_sales,
            ele.getMenge_stk
            )
         
          salesUpdateOrInsertArtlist += (artupdate)
        }
        if (!isExists) {
         //log.info("Article is not existing in the CZ for Sales inframtion update -->" + ele.getArtNumber + "" + ele.getVar + " " + ele.getBundle +" StoreId" +ele.getStoreId)
          val artupdate = new OBUSalesResArtEntity(
            ele.getArtNumber,
            ele.getVar,
            ele.getBundle,
            ele.getStoreId,
            "false",
            ele.getPromo_sales,
            ele.getStd_sales,
            ele.getMenge_stk            
            )
          salesUpdateOrInsertArtlist += (artupdate)
        }
      })
      salesUpdateOrInsertArtlist.filter(_.getMatch.equalsIgnoreCase("true")) foreach (uptele => {
        uptPstmt = con.prepareStatement(updateSalesInfoForArt)
        uptPstmt.setString(1, uptele.getPromo_sales)
        uptPstmt.setString(2, uptele.getStd_sales)
        uptPstmt.setString(3, uptele.getMenge_stk) 
        //uptPstmt.setString(4, "OBUSERVICE")
        uptPstmt.setInt(4, uptele.getArtNumber)
        uptPstmt.setInt(5, uptele.getVar)  
        uptPstmt.setInt(6, uptele.getBundle)
        uptPstmt.setInt(7, uptele.getStore)         
        uptPstmt.executeUpdate()

      })

    } catch {
      case sqlE: SQLException => {
        log.error("upateOBUSalesInfo failed due to ",sqlE )
        throw sqlE
      }
      case e: Throwable => {
        log.error("upateOBUSalesInfo failed", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
      if (uptPstmt != null) uptPstmt.close()
    }
    salesUpdateOrInsertArtlist
  }
  
  
  def updateExpToMdls(artListToUpdate: ListBuffer[OBUServiceResEntity]){
    var con: Connection = null
    var uptPstmt: PreparedStatement = null
    try {
      con = RootApp.datasource.getConnection()
      uptPstmt = con.prepareStatement(updateExpToMdls)     
      artListToUpdate.filter(_.getMatch.equalsIgnoreCase("true")).foreach (uptele => {
       //  uptPstmt.setLong(1, uptele.getSaleOrdNum)
        uptPstmt.setString(1, "OBUSERVICE")
        uptPstmt.setLong(2, uptele.getTidToupdate)
        uptPstmt.setLong(3, uptele.getArtNumber)
        uptPstmt.setLong(4, uptele.getVar)  
         uptPstmt.setLong(5, uptele.getBundle)
        uptPstmt.executeUpdate()
        
      })

    } catch {
      case sqlE: SQLException => {
        log.error("updateExpToMdls failed due to ",sqlE )
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateExpToMdls failed", e)
        throw e
      }
    } finally {
      if (con != null) con.close()
      if (uptPstmt != null) uptPstmt.close()
    }
    
  }
  
  
  def updateFinalAllocatedQtyToArt(artListToUpdate: ListBuffer[OBUServiceResEntity]){
    var con: Connection = null
    var uptPstmt: PreparedStatement = null
    try {
      con = RootApp.datasource.getConnection()
      uptPstmt = con.prepareStatement(updateFinalAllocationQtyForArt)    
      artListToUpdate.filter(_.getMatch.equalsIgnoreCase("true")).filter(!_.getOrderType.equalsIgnoreCase("PRED")) foreach (uptele => {        
        uptPstmt.setInt(1, uptele.getWish)
        uptPstmt.setLong(2, uptele.getSaleOrdNum)
        uptPstmt.setString(3, "OBUSERVICE")
        uptPstmt.setLong(4, uptele.getTidToupdate)
        uptPstmt.setLong(5, uptele.getArtNumber)
        uptPstmt.setLong(6, uptele.getVar)  
         uptPstmt.setLong(7, uptele.getBundle)
        uptPstmt.executeUpdate()
        })

    } catch {
      case sqlE: SQLException => {
        log.error("updateFinalAllocatedQtyToArt failed due to ",sqlE )
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateFinalAllocatedQtyToArt failed", e)
        throw e
      }
    } finally {
      if (con != null) con.close()
      if (uptPstmt != null) uptPstmt.close()
    }
    
  }
  def insertOrUpdateFinalAllocatedQtyToArt( artListToUpdate: ListBuffer[OBUServiceResEntity],artFinalListForExportList:ListBuffer[OBUServiceArtEntity],filter:OBUProjEntity){
     var con: Connection = null
	   var result = 0
	   var insertQuery = ""
	   var childinsertQuery=""
	   var pstmt: PreparedStatement = null
     var pstmtAdd: PreparedStatement = null
     var uptPstmt: PreparedStatement = null
	   
 		try {
 		    
 		    var qty = 0f
	      var dcNo=0
        var ordDay=""
 		    var isExcuteHeadIns = false
 		  
 		      con = RootApp.datasource.getConnection()
 		      
 		      /* Get the required insert query to insert records in zb_bestellung */
 		      insertQuery = getInsertSTASQuery()
          val pstmt = con.prepareStatement(insertQuery)
          
           /* Prepare the insert statement for zb_bkz_verteilung */
          childinsertQuery = getInsertDistributeQuery()
          val pstmtAdd = con.prepareStatement(childinsertQuery)
 		      
 		    
				  val uptPstmt = con.prepareStatement(updateFinalAllocationQtyForArt) 
				 

            //get eksg_xd_id
            var eksg=geteksgid(filter.puar,con)
            
 				   artListToUpdate.filter(_.getMatch.equalsIgnoreCase("true")).filter(!_.getOrderType.equalsIgnoreCase("PRED")) foreach (uptele => {  
 				     
 				    var dcFind=artFinalListForExportList.groupBy{ element =>( element.getArtNumber,element.getVar,element.getBundle,element.getStoreId)}
            var key=(uptele.getArtNumber,uptele.getVar,uptele.getBundle,uptele.getStore)
            if(dcFind.contains(key)){
            var getDc = dcFind.get(key).get
             dcNo=getDc.head.getDcNo
             ordDay=getDc.head.getOrderDate
            }
 				     
 				    val projVLID = getProjectVlXdId(filter.proId.toInt, con)
 				     
 				    var projektartikel_xd_id=getprojektartikel_xd_id(filter.proId,uptele.getArtNumber,con)

            //get the existing TID for the store and same distribution delivery day*/
            var tid = getExistingTIDstas(uptele.getStore, projVLID, dcNo, DateUtil.toSqlDate(filter.delDate), DateUtil.toSqlDate(ordDay), con)
            
            //checks if there is same distribution with tid,art_nr,var,gebi and store
            var childcheck = checkExistingChild(tid, uptele.getArtNumber, uptele.getVar,uptele.getBundle,uptele.getStore, con)

  			     	
            if (tid == -1) {
              /** Create new tid for the DB table ZB_BESTELLUNG */
            tid = getTID(con)

            pstmt.setLong(1, tid)
            /* Here assign the values and insert a record for each store stEnty in header table */
            pstmt.setDate(2, DateUtil.toSqlDate(ordDay))
            pstmt.setDate(3, DateUtil.toSqlDate(filter.delDate))
            pstmt.setInt(4, filter.cutOff)
            pstmt.setInt(5, dcNo)
            pstmt.setInt(6, eksg)
            pstmt.setInt(7, projVLID)
            pstmt.setInt(8, uptele.getStore)
            pstmt.setInt(9, RootApp.vl_HierLfd)

            /* To set the maintenance fields */
            pstmt.setString(10, "OBUSERVICE")
            pstmt.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmt.setString(12, "OBUSERVICE")
            pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmt.setInt(14, filter.proId.toInt)

            /* To execute the query to insert a record*/
             pstmt.addBatch()
             isExcuteHeadIns = true
              }
 				    if(childcheck==false){
 				      
 			      pstmtAdd.setLong(1, tid)
        /* tid_lief will added below from order entity */
            pstmtAdd.setLong(2, 0)
            pstmtAdd.setInt(3, uptele.getArtNumber)
            pstmtAdd.setInt(4, uptele.getVar)
            pstmtAdd.setInt(5, uptele.getBundle)
            pstmtAdd.setInt(6, 0)
            pstmtAdd.setFloat(7, uptele.getWish)
            pstmtAdd.setFloat(8, 0)
            pstmtAdd.setFloat(9, 0)
            pstmtAdd.setFloat(10, 0)
            pstmtAdd.setFloat(11, uptele.getWish)
            pstmtAdd.setFloat(12, 0)
            pstmtAdd.setFloat(13, 0)
            pstmtAdd.setFloat(14, 0)
            pstmtAdd.setNull(15, java.sql.Types.FLOAT) //LETZTE_GES_MENGE
            pstmtAdd.setInt(16, 0) //MARKT_BESTELL_POS_1
            pstmtAdd.setInt(17, 0)
            pstmtAdd.setInt(18, 0)
            pstmtAdd.setInt(19, 0)
            pstmtAdd.setLong(20, uptele.getSaleOrdNum) //MARKT_BESTELL_NR_1
            pstmtAdd.setInt(21, 0)
            pstmtAdd.setInt(22, 0)
            pstmtAdd.setInt(23, 0)
            pstmtAdd.setFloat(24, 0)
            pstmtAdd.setInt(25, 0)
 			      pstmtAdd.setInt(26, 0)
            pstmtAdd.setInt(27, 0)
            pstmtAdd.setInt(28, 1)
            pstmtAdd.setString(29, "EPR")
            pstmtAdd.setString(30, "EXP")
      /* To set the maintenance fields */
            pstmtAdd.setString(31, "OBUSERVICE")
            pstmtAdd.setTimestamp(32, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtAdd.setString(33, "OBUSERVICE")
            pstmtAdd.setTimestamp(34,DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtAdd.setInt(35, 0)
            pstmtAdd.setInt(36, 0) //BESTELLUNG_ZUGEORDNET
            pstmtAdd.addBatch()
 				     }
 				    if(childcheck==true){
 				    uptPstmt.setInt(1, uptele.getWish)
            uptPstmt.setLong(2, uptele.getSaleOrdNum)
            uptPstmt.setString(3, "OBUSERVICE")
            uptPstmt.setLong(4, uptele.getTidToupdate)
            uptPstmt.setLong(5, uptele.getArtNumber)
            uptPstmt.setLong(6, uptele.getVar)  
            uptPstmt.setLong(7, uptele.getBundle)
            uptPstmt.addBatch()
 				     }
            })
            if (isExcuteHeadIns) pstmt.executeBatch()
            pstmtAdd.executeBatch()
            uptPstmt.executeBatch()
 				  	
		  } catch {
			case sqlE:SQLException => { 
				log.error("insertOrUpdateFinalAllocatedQtyToArt()Insert operation is failed: for article: Query:"  ,sqlE)
				result = -1  
				throw sqlE
			}
			case e: Throwable => {
				log.error("insertOrUpdateFinalAllocatedQtyToArt()Insert operation is failed: for article: Query:"  ,e)
				result = -1 
				throw e
			}						
		} finally {
				/* do finally operations */
		    	if (pstmt != null) pstmt.close()
		    	if(pstmtAdd != null) pstmtAdd.close()
		    	if (uptPstmt != null) uptPstmt.close()
		}//end of try
 		  
 result
 } ///insertHeaderTabRecord 
  
    
   
 
 def insertFinalAllocatedQtyToArt(artListToInsert: ListBuffer[OBUServiceResEntity],artFinalListForExportList:ListBuffer[OBUServiceArtEntity],filter:OBUProjEntity) {
  
    var con: Connection = null 
    var result = 0
    var pstmtHead: PreparedStatement = null
    var pstmtChild: PreparedStatement = null
    var pstmtChildupdate: PreparedStatement = null

    try {
      
      con = RootApp.datasource.getConnection()
      /*insert into header table zb_bestellung*/
      pstmtHead = con.prepareStatement(query4DistHeaderTab)

      /*insert into child  table zb_bkz_verteilung*/
      pstmtChild = con.prepareStatement(query4DistChildTab)
      
      /*update sum of all wish into  child  table zb_bkz_verteilung*/
      pstmtChildupdate = con.prepareStatement(query4DistChildupdateTab)


      var isExcuteHeadIns = false
      var dcNo=0
      var ordDay=""
      var WishSum=0f
      var soNr: Long = 0l
      
          artListToInsert.filter(_.getMatch.equalsIgnoreCase("true")).filter(_.getOrderType.equalsIgnoreCase("PRED")) foreach(stEle => {
           
            var dcFind=artFinalListForExportList.groupBy{ element =>( element.getArtNumber,element.getVar,element.getBundle,element.getStoreId)}
            var key=(stEle.getArtNumber,stEle.getVar,stEle.getBundle,stEle.getStore)
            if(dcFind.contains(key)){
            var getDc = dcFind.get(key).get
             dcNo=getDc.head.getDcNo
             ordDay=getDc.head.getOrderDate
            }
            var projektartikel_xd_id=getprojektartikel_xd_id(filter.proId,stEle.getArtNumber,con)
            var updatedWish=artListToInsert.groupBy{ element =>( element.getArtNumber,element.getVar,element.getBundle,element.getStore)}
              WishSum=0
              if(updatedWish.contains(key)){
              var quantity = updatedWish.get(key).get
              var totalWish=quantity.foldLeft(0f)(_ + _.getWish)
              WishSum=totalWish
			  soNr=quantity.head.getSaleOrdNum
              }
           
            val projVLID = getProjectVlXdId(filter.proId.toInt, con)
                       
            def changeDateFormatFromAnother(str: String):Option[Date]={
            val inputFormat = new SimpleDateFormat("yyyy-MM-dd hh:mm:ss");
            val outputFormat = new SimpleDateFormat("yyyyMMdd");
            val simpleDateFormat = new SimpleDateFormat("yyyyMMdd")
            simpleDateFormat.setLenient(false)
            try {
            val outforDate = outputFormat.format(inputFormat.parse(str));
              Some(simpleDateFormat.parse(outforDate))
              }
            catch {
            case e: Throwable => {
            log.error("date conversion failed", e)
              throw e
             }
            }
            }
            
             val Date=changeDateFormatFromAnother(stEle.getDelDate)
             val DeldateSync = DateUtil.toSqlDateSync(Date.get)
             val ordDateSync = DateUtil.toSqlDateSync(ordDay)
             log.info("OBU Entity Date : "+stEle.getDelDate+" formatted Date from simple date: "+Date.get+" sql Date sync DelDate: "+DeldateSync+" sql Date sync ordDate : "+ordDateSync)
            //get the existing TID for the store and same distribution delivery day*/
            var tid = getExistingTID(stEle.getStore, projVLID, dcNo, DeldateSync, ordDateSync, con)
            
            //checks if there is same distribution with tid,art_nr,var,gebi and store
            var childcheck = checkExistingChild(tid, stEle.getArtNumber, stEle.getVar,stEle.getBundle,stEle.getStore, con)

            //get eksg_xd_id
            var eksg=geteksgid(filter.puar,con)
            
            /*if record already exists in header table skip the insert in header table */
            if (tid == -1) {

              /* Get the TID from the sequence TID_SEQ  */
              tid = getTID(con)
              /*setting required parameter to header table zb_bestellung */
              pstmtHead.setLong(1, tid) //TID
              pstmtHead.setDate(2, ordDateSync) // distribution Order Day
              pstmtHead.setDate(3, DeldateSync) // distribution delivery Day
              pstmtHead.setInt(4, dcNo) //LAGER_LIEF_NR
              pstmtHead.setInt(5,filter.proId.toInt) //PROJEKT_XD_ID
              pstmtHead.setInt(6, projVLID) //projekt_vl_xd_id
              pstmtHead.setInt(7, stEle.getStore) // HIER_LFD    (store id)  
              pstmtHead.setInt(8, RootApp.vl_HierLfd) // HIER_LFD   
              /* To set the maintenance fields */
              pstmtHead.setString(9, "OBUSERVICE")
              pstmtHead.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setString(11,"OBUSERVICE")
              pstmtHead.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setDate(13,DateUtil.toSqlDate()) // LIEFER_DAT_LETZT
              pstmtHead.setInt(14,eksg) // Puar id

              pstmtHead.addBatch()
              isExcuteHeadIns = true
            }

            /*setting required parameter to child table zb_bkz_verteilung */
            if(childcheck==false){
              
            pstmtChild.setLong(1, tid) // TID
            pstmtChild.setLong(2, 0) // TID_LIEF
            pstmtChild.setInt(3, stEle.getArtNumber) // ART_NR
            pstmtChild.setInt(4, stEle.getVar) // VAR
            pstmtChild.setInt(5, stEle.getBundle) // GEBI_NR
            pstmtChild.setInt(6, 0) // SUBSYS_ART_NR
            pstmtChild.setFloat(7, stEle.getWish) // AKT_MENGE_1
            pstmtChild.setInt(8, 0) // AKT_MENGE_2
            pstmtChild.setInt(9, 0) // AKT_MENGE_3
            pstmtChild.setInt(10,0) // AKT_MENGE_4
            
            
           
            pstmtChild.setLong(11, soNr) // MARKT_BESTELL_NR_1
            pstmtChild.setLong(12, 0) // MARKT_BESTELL_NR_2
            pstmtChild.setLong(13, 0) // MARKT_BESTELL_NR_3
            pstmtChild.setLong(14, 0) // MARKT_BESTELL_NR_4
            pstmtChild.setInt(15, 0) // MIAB_MENGE
            pstmtChild.setInt(16, 0) // VIELFACH_KZ
            pstmtChild.setString(17, "INITIAL") // STATUS
          
            /*setting the export_nummer to make separate group based on the article(s) */
            pstmtChild.setInt(18, 0)
            pstmtChild.setString(19, "EPR") // STATUS_EXPORT_STORE
            pstmtChild.setString(20, "EXP") // STATUS_EXPORT_MDLS
             

            /* To set the maintenance fields */
            pstmtChild.setString(21,"OBUSERVICE") //ERST_PERS_NR
            pstmtChild.setTimestamp(22, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
            pstmtChild.setString(23, "OBUSERVICE") //AEND_PERS_NR
            pstmtChild.setTimestamp(24, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT
            pstmtChild.setInt(25,projektartikel_xd_id.toInt) // PROJEKTARTIKEL_XD_ID
            pstmtChild.addBatch()
            }//end of case childcheck
            
            if(childcheck==true){
              pstmtChildupdate.setFloat(1, WishSum)
               pstmtChildupdate.setLong(2, tid)
              pstmtChildupdate.setInt(3, stEle.getArtNumber)
              pstmtChildupdate.setInt(4, stEle.getVar)
              pstmtChildupdate.setInt(5, stEle.getBundle)
              pstmtChildupdate.addBatch()
            }
              
            
          }) // end of article loop
          if (isExcuteHeadIns) pstmtHead.executeBatch()
          pstmtChild.executeBatch()
          pstmtChildupdate.executeBatch()
          
        } // end of case false
        

     catch {
      case sqlE: SQLException => {
        log.error("updateExpToMdls failed due to ",sqlE )
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateExpToMdls failed", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmtHead != null) pstmtHead.close()
      if (pstmtChild != null) pstmtChild.close()

    } //end of try
    result
  } // end of insertFinalAllocatedQtyToArt

 /* To get the sales line id by giving project ID */
  def getProjectVlXdId(projXdId: Long, con: Connection): Int = {
    var result: Int = -1
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(sqlToFetchProjVlXdId)
      log.debug(" sqlToFetchProjVlXdId=> " + sqlToFetchProjVlXdId)
      pstmt.setLong(1, projXdId)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("PROJEKT_VL_XD_ID")
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error(" OMSDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getProjectVlXdId  
  
  /* get the existing tid for the existing distribution store */
  def getExistingTID(stHierLfd: Int, projVLID: Int, dcNo: Int, delDay: Date, distDay: Date, con: Connection, distTyp: String = RootAppConstants.PRED_TYP): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug(" sqlToFetchExistingTID=> " + sqlToFetchExistingTID)
      pstmt = con.prepareStatement(sqlToFetchExistingTID)
      pstmt.setDate(1, DateUtil.toSqlDate(distDay)) // distribution order day
      pstmt.setDate(2, DateUtil.toSqlDate(delDay)) // distribution delivery day
      pstmt.setInt(3, dcNo)
      pstmt.setInt(4, stHierLfd)
      pstmt.setInt(5, projVLID)
      pstmt.setString(6, distTyp)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("tid")
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getExistingTID 
  
  def getExistingTIDstas(stHierLfd: Int, projVLID: Int, dcNo: Int, delDay: Date, distDay: Date, con: Connection, distTyp: String = RootAppConstants.STAS_TYP): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug(" sqlToFetchExistingTID=> " + sqlToFetchExistingTIDstas)
      pstmt = con.prepareStatement(sqlToFetchExistingTIDstas)
      pstmt.setDate(1, DateUtil.toSqlDate(distDay)) // distribution order day
      pstmt.setDate(2, DateUtil.toSqlDate(delDay)) // distribution delivery day
      pstmt.setInt(3, dcNo)
      pstmt.setInt(4, stHierLfd)
      pstmt.setInt(5, projVLID)
      pstmt.setString(6, distTyp)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("tid")
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getExistingTID 
  
  def checkExistingChild(tid: Long, artNr: Int, varNr: Int, gebi: Int,store:Int, con: Connection): Boolean = {
    var result: Boolean = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" sqlToCheckExistingChildRecord=> " + sqlToCheckExistingChildRecord)
      pstmt = con.prepareStatement(sqlToCheckExistingChildRecord)
      pstmt.setLong(1, tid)
      pstmt.setInt(2, artNr) 
      pstmt.setInt(3, varNr)
      pstmt.setInt(4, gebi)
      pstmt.setInt(5, store)
     
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = true
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => checkExistingChild ()  Getting  exisitingchild  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  checkExistingChild ()  Getting  exisitingchild failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of checkExistingChild 

 
  def geteksgid(puar:Int,con: Connection): Int = {
    var result: Int=0
    var pstmt: PreparedStatement = null
    try {
      log.debug(" geteksgid=> " + geteksgid)
      pstmt = con.prepareStatement(geteksgid)
      pstmt.setInt(1, puar)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("eksg_xd_id")
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => geteksgid ()  Getting  geteksgid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  geteksgid ()  Getting  geteksgid failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of geteksgid
  
  /* get the existing tid for the existing distribution store */
  def getprojektartikel_xd_id(proId:String,artNr:Int,con: Connection): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug(" getprojektartikel_xd_id=> " + sqlToFetchprojektartikelxdid)
      pstmt = con.prepareStatement(sqlToFetchprojektartikelxdid)
      pstmt.setLong(1, proId.toInt)
      pstmt.setInt(2, artNr)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("projektartikel_xd_id")
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => sqlToFetchprojektartikelxdid ()  Getting  projektartikel_xd_id  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  sqlToFetchprojektartikelxdid ()  Getting  projektartikel_xd_id failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getprojektartikel_xd_id 
  
  def checkProjDoneForExport(proj: OBUProjEntity):Boolean = {
    var con: Connection = null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
   var projReady = false
    try {
      con = RootApp.datasource.getConnection()      
      pstmt = con.prepareStatement(checkProjStatus)
      pstmt.setInt(1, proj.proId.toInt)
        pstmt.setDate(2, DateUtil.toSqlDate(proj.ordDate))
        pstmt.setDate(3, DateUtil.toSqlDate(proj.delDate))
        pstmt.setInt(4, proj.cutOff)
        rs = pstmt.executeQuery()
        while (rs.next()) {
        val count = rs.getInt("rec_count")
        if(count >0) projReady =false else projReady = true       
        }
    } catch {
      case sqlE: SQLException => {
        log.error("checkProjDoneForExport failed due to ", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("checkProjDoneForExport failed", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    projReady
  }
   /**
   * Generate sequence ID  for the table zb_bestellung table from the sequence  TID_SEQ
   */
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
        log.error(" OMSDCUDGlue() => getTID() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() => getTID() is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getTID 
  
   /**
  * Generate ID  for the table markt_best_temp_xd_id
  */
  def getParentIdForStoreHierLfd(ordDay:String, StoreHierLfd:Int,cutOffTime:Int,puar:Int,proId:Long,pstmt:PreparedStatement, con: Connection ): Long = {
        var seq: Long  = -1;
        var rs : ResultSet = null
        
		try {
		  
			pstmt.setInt(1,StoreHierLfd)
			pstmt.setDate(2,DateUtil.toSqlDate(ordDay))
			pstmt.setInt(3,cutOffTime)
			pstmt.setInt(4,puar.toInt)
      pstmt.setLong(5,proId)
			if (con != null) {
				rs = pstmt.executeQuery()
				if (rs.next()) seq = rs.getLong("id")
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("getParentIdForStoreHierLfd() is failed:" ,sqlE)
				
				throw sqlE
			}
			case e: Throwable => {
				log.error("getParentIdForStoreHierLfd() is failed:" ,e)  
				throw e
			}						
		} finally {
		  if (rs != null) rs.close() 	
		}//end of try
	seq  	    	
  }//end of getParentIdForStoreHierLfd 
  
   /**
  * Generate ID  for the table markt_best_temp_xd_id
  */
  def getParentId(pstmt:PreparedStatement, con: Connection ): Long = {
        var seq: Long  = -1;
		try {
			if (con != null) {
				var rs = pstmt.executeQuery()
				if (rs.next()) seq = rs.getLong("id")
			    if (rs != null) rs.close() 	 	
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("getParentId() is failed:" ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("getParentId() is failed:" ,e)  
				throw e
			}						
		} finally {
		}//end of try
	seq  	    	
  }//end of getParentId 
  
   /**
  * check child rec existence
  */
  def isChildRecExists(pos:Int, projArtXdId:Long,parentId:Long,pstmt:PreparedStatement, con: Connection ): Boolean = {
        var result: Boolean  = false
        var rs : ResultSet = null
		try {

			//pstmt.setInt(1,pos)
			pstmt.setLong(1, projArtXdId)
			pstmt.setLong(2, parentId)
			if (con != null) {
				rs = pstmt.executeQuery()
				if (rs.next()) 
				  { val cnt = rs.getLong("cnt")
				  	if(cnt ==0 ) result = false else result= true
				  } 
				
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("isChildRecExists() is failed:" ,sqlE)
				
				throw sqlE
			}
			case e: Throwable => {
				log.error("isChildRecExists() is failed:" ,e)  
				throw e
			}						
		} finally {
		  if (rs != null) rs.close() 	 
		}//end of try
	result  	    	
  }//end of isChildRecExists 
  
   /**
  * Generate new getVorbestArtXdId
  */
  def getChildId(pstmt:PreparedStatement, con: Connection ): Long = {
        var seq: Long  = -1
        var rs : ResultSet = null
		try {
			if (con != null) {
				rs = pstmt.executeQuery()
				if (rs.next()) seq = rs.getLong("id")
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("getChildId is failed:" ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("getChildId is failed:" ,e)  
				throw e
			}						
		} finally {
		  if (rs != null) rs.close()
		}//end of try
	seq  	    	
  } //end of getChildId 
  

  val checkProjStatus = """select count(1) rec_count
from zb_bestellung b, zb_Bkz_Verteilung v
where 1 = 1
and b.projekt_xd_id = ?
and trunc(b.bestell_dat) = trunc(?)
and b.tid = v.tid
and v.Status_Export_Store = 'NEW'
and b.liefer_dat = trunc(?)
and b.ERSTE_ZWEITE_LIEF_KZ=?
"""

  val wsExportQry = """
    SELECT distinct p.projekt_name as proName, 
     l.projekt_xd_id  as proId,
     l.hier_lfd as slHierNo,
     l.order_date as ordDate,
     l.liefertag_1 as delDate1,
     l.liefertag_2 as delDate2,
      puar.eksg as puar ,
      p.is_split_allowed as isSplitAllowed ,
      p.PORT1 as port1,
      p.PORT2 as port2,
      p.IS_AUTO_EXP_ALLOWED as isAutoExport,
      p.kz_sortiment_typ as proType,
      p.AUTOEXP_PORT1_STATUS as AUTOEXP_PORT1_STATUS,
      p.AUTOEXP_PORT2_STATUS as AUTOEXP_PORT2_STATUS,
      puarbest.port1 puarport1,
      puarbest.port2 puarport2,
      p.PUSH_THROUGH PushThrough,
      p.WS_EXPORT as WSEXPORT
      
      FROM zb_t_liefertage l, zb_projekte_xd p,zb_eksg_xd puar , zb_eksg_best_ende_xd puarBest  
      WHERE TRUNC(order_date) = TRUNC(SYSDATE)
and l.projekt_xd_id = p.projekt_xd_id
and puar.eksg_xd_id = puarBest.eksg_xd_id
and puar.eksg_xd_id = l.eksg
--and p.is_auto_exp_allowed = 1
and p.kz_sortiment_typ=2
and p.push_through=1
and p.WS_EXPORT=1
and puarbest.hier_lfd_markt is null
ORDER BY order_date DESC, l.projekt_xd_id
    """

  val allArticlesForExport = """
    select distinct b.tid, b.PROJEKT_XD_ID,b.LAGER_LIEF_NR, b.bestell_dat, b.liefer_dat, b.bestell_typ, 
b.hier_lfd, v.art_nr, v.var, v.gebi_nr, v.soll_menge_1 soll_menge, v.MARKT_BESTELL_NR_1-1000 sorNum  from zb_bestellung b,
       zb_bkz_verteilung v
where b.tid = v.tid
   and trunc(b.bestell_dat) = trunc(?)
  and trunc(b.liefer_dat) = trunc(?)
   and b.projekt_xd_id = ?
   and v.STATUS_EXPORT_STORE ='NEW'  
   and b.bestell_typ ='STAS'  
    """
  
   val unionallArticlesForExport = """
    union
select distinct b.tid, b.PROJEKT_XD_ID,b.LAGER_LIEF_NR, b.bestell_dat, b.liefer_dat, b.bestell_typ, 
b.hier_lfd, v.art_nr, v.var, v.gebi_nr, v.soll_menge_1 soll_menge, v.MARKT_BESTELL_NR_1-1000 sorNum  from zb_bestellung b,
       zb_bkz_verteilung v
where b.tid = v.tid
   and trunc(b.bestell_dat) = trunc(?)
  and trunc(b.liefer_dat) = trunc(?)
   and b.projekt_xd_id = ?
   and v.STATUS_EXPORT_STORE = 'EPR'  
   and b.bestell_typ ='PRED'
    """
   
   val unionBC2allArticlesForExport="""
     union
     SELECT
distinct 1 tid,p.PROJEKT_XD_ID,ma.lief_nr,trunc(sysdate) bestell_dat,(select liefertag_1 from ZB_T_LIEFERTAGE where projekt_xd_id=p.projekt_xd_id
and trunc(order_date)=trunc(sysdate) and rownum<2) liefer_dat,'STAS' BESTELL_TYP,ma.hier_lfd,art.art_nr,art.var,art.gebi_nr,0 soll_menge,0 sorNum
FROM
zb_projektartikel_xd art,
zb_projekte_xd p,
zb_ma_nww_aufl_dat ma
WHERE
1 = 1
AND ma.art_nr = art.art_nr
AND ma.var = art.var
AND ma.ek_gebi_nr = art.gebi_nr
AND trunc(SYSDATE) BETWEEN art.gueltig_ab AND art.gueltig_bis
AND art.projekt_xd_id = p.projekt_xd_id
and p.projekt_xd_id=?
AND trunc(SYSDATE) BETWEEN p.zeitr_von AND p.zeitr_bis
AND p.push_through = 1
AND p.kz_sortiment_typ = 2
AND ma.lief_nr IN (
SELECT
lief_nr
FROM
zb_laeger
)
AND trunc(SYSDATE) BETWEEN ma.gueltig_ab AND ma.gueltig_bis
AND aktiv_status = 0
AND gueltig_kz = 1
AND sperr_stat = 2
          """

  val getArtForUpdate = """
    select  distinct b.tid,b.PROJEKT_XD_ID, b.bestell_dat, b.liefer_dat, b.bestell_typ, b.projekt_xd_id, 
b.hier_lfd, v.art_nr, v.var, v.gebi_nr, v.soll_menge_1 soll_menge, v.MARKT_BESTELL_NR_1  sorNum
  from zb_bestellung b,
       zb_bkz_verteilung v,
       zb_projekte_xd p
where b.tid = v.tid
   and trunc(b.bestell_dat) = trunc(?)
   and trunc(b.liefer_dat) = trunc(?)
   and p.projekt_xd_id = b.projekt_xd_id
   and trunc(sysdate) between p.zeitr_von and p.zeitr_bis
   and b.bestell_typ in ('STAS','BBST')
   and b.hier_lfd = ?
   and v.art_nr = ?
   and v.var = ?
   and v.gebi_nr = ?
    """
  
  
  val getArtAllocatedQtyFinalUpdateQuery = """
    select  distinct b.tid,b.bestell_dat, b.liefer_dat, b.bestell_typ,b.Lager_Lief_Nr, b.projekt_xd_id,
b.hier_lfd, v.art_nr, v.var, v.gebi_nr, sum(v.akt_menge_1) akt_menge, v.MARKT_BESTELL_NR_1  sorNum
  from zb_bestellung b,
       zb_bkz_verteilung v,
       zb_projekte_xd p
where b.tid = v.tid
   and trunc(b.bestell_dat) = trunc(?)
   and trunc(b.liefer_dat) = trunc(?)
   and p.projekt_xd_id = b.projekt_xd_id
   and trunc(sysdate) between p.zeitr_von and p.zeitr_bis
   and b.bestell_typ in ('STAS','BBST')
   and v.STATUS_EXPORT_STORE in('EXP')
   and v.STATUS_EXPORT_MDLS in('EXP')
   and b.hier_lfd = ?
   and v.art_nr = ?
   and v.var = ?
   and v.gebi_nr = ?
   group by b.tid,b.bestell_dat, b.liefer_dat, b.bestell_typ,b.Lager_Lief_Nr, b.projekt_xd_id,
  b.hier_lfd, v.art_nr, v.var, v.gebi_nr, v.MARKT_BESTELL_NR_1
    """

  val getArtAllocatedQtyFinalUpdateQueryForPred = """
    select  distinct b.tid,b.bestell_dat, b.liefer_dat, b.bestell_typ,b.Lager_Lief_Nr, b.projekt_xd_id,
b.hier_lfd, v.art_nr, v.var, v.gebi_nr, sum(v.akt_menge_1) akt_menge, v.MARKT_BESTELL_NR_1  sorNum
  from zb_bestellung b,
       zb_bkz_verteilung v,
       zb_projekte_xd p
where b.tid = v.tid
   and trunc(b.bestell_dat) = trunc(?)
   and p.projekt_xd_id = b.projekt_xd_id
   and trunc(sysdate) between p.zeitr_von and p.zeitr_bis
   and b.bestell_typ in ('PRED')
   and v.STATUS_EXPORT_STORE in('EXP')
   and v.STATUS_EXPORT_MDLS in('EXP')
   and b.hier_lfd = ?
   and v.art_nr = ?
   and v.var = ?
   and v.gebi_nr = ?
   group by b.tid,b.bestell_dat, b.liefer_dat, b.bestell_typ,b.Lager_Lief_Nr, b.projekt_xd_id,
  b.hier_lfd, v.art_nr, v.var, v.gebi_nr, v.MARKT_BESTELL_NR_1"""
  
  val updateQtyForArt = """update zb_bkz_verteilung v set v.soll_menge_1 = ?, v.AEND_PERS_NR =?,
    v.LETZ_AEND_DAT = sysdate where v.tid = ? and v.art_nr =? and v.var=? and v.gebi_nr =? """
  
  val updateFinalAllocationQtyForArt = """update zb_bkz_verteilung v set v.STATUS_EXPORT_STORE ='EPR',v.STATUS_EXPORT_MDLS ='EXP', v.akt_menge_1 = ?, v.MARKT_BESTELL_NR_1 =? ,v.AEND_PERS_NR =?,
    v.LETZ_AEND_DAT = sysdate where v.tid = ? and v.art_nr =? and v.var=? and v.gebi_nr =? and  v.STATUS_EXPORT_STORE!='EXP' """
  
  
  val updateExpToMdls = """
update zb_bkz_verteilung v set v.STATUS_EXPORT_MDLS ='EXP',v.AEND_PERS_NR =?,v.LETZ_AEND_DAT=sysdate
where v.tid = ? and v.art_nr =? and v.var=? and v.gebi_nr =? """

   val allArtsForSalesUpdate = """
    SELECT DISTINCT sales.ART_NR ,sales.VAR,sales.GEBI_NR,hier_lfd, promo_sales, std_sales, menge_stk
FROM zb_t_markt_sales sales,
zb_projekte_xd p,
zb_projektartikel_xd art
WHERE TRUNC (trans_dat) = trunc(sysdate-1)
AND p.projekt_xd_id = art.projekt_xd_id
AND sales.art_nr = art.art_nr
AND sales.var = art.var
AND sales.gebi_nr = art.gebi_nr
AND TRUNC (SYSDATE) BETWEEN art.gueltig_ab AND art.gueltig_bis
AND TRUNC (SYSDATE) BETWEEN p.zeitr_von AND p.zeitr_bis
AND p.push_through = 1
AND ws_export = 1"""
   
   val getArtForSalesInfoUpdate = """
    select DISTINCT ART_NR ,VAR,GEBI_NR,hier_lfd, promo_sales, std_sales, menge_stk from ZB_T_MARKT_SALES where TRANS_DAT = trunc(sysdate-1)
and art_nr=? and var =? and gebi_nr =? and hier_lfd =?
    """
   val updateSalesInfoForArt = """ update ZB_T_MARKT_SALES set promo_sales =?, std_sales=? , menge_stk=? where TRANS_DAT = trunc(sysdate-1) and art_nr =? and var=? and gebi_nr =? and hier_lfd= ? """
  
    val query4DistHeaderTab="""
      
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
						          LETZ_AEND_DAT,
    							  LIEFER_DAT_LETZT,
    							  EKSG_XD_ID 
						    	) values(
						    	 ?			    --  TID          1
						        ,null 			--  BESTELL_NR   2                                                        
						        ,'""" + distTyp + """'     --  BESTELL_TYP                                                         
						        ,?             --  BESTELL_DAT  3                                                      
						        ,?             --  LIEFER_DAT   4                                                       
						        ,1       	   --  ERSTE_ZWEITE_LIEF_KZ                                               
						        ,null          --  LIEF_NR                                                         
						        ,?             --  LAGER_LIEF_NR    5                                                  
						        ,'""" + intiStatus + """'     --  STATUS                                                             
						        ,null          --  BESTELL_STATUS                                                     
						        ,null          --  BESTELL_ART                                                         
						        ,?          --  PROJEKT_XD_ID    6                                                     
						        ,?          --  PROJEKT_VL_XD_ID 7                                                       
						        ,?          --  HIER_LFD    (store id)                                              
						        ,?          --  HIER_LFD_VL                                                        
						        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
						        ,null       --  LIEFER_DAT_NAECHST                                                 
						        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
						        ,null       --  FAX_STATUS                                                         
						        ,null       --  KOMMENTAR                                                          
						        ,?          --  ERST_PERS_NR  8                                                        
						        ,?          --  ERST_DAT      9                                                       
						        ,?          --  AEND_PERS_NR  10                                                       
						        ,?         --  LETZ_AEND_DAT 11
						        ,?         --  LIEFER_DAT_LETZT 12
						        ,?           --  EKSG_XD_ID 13 
						        )
    
    
    """
	
						        
						        val query4DistChildTab="""
						          
						          
						          
						          
						          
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
												,WA_MENGE                       
												,WA_BOX                         
												) 
										values (
										        ?            ----TID                            
										       ,?             ----TID_LIEF                       
										       ,?             ----ART_NR                         
										       ,?             ----VAR                            
										       ,?             ----GEBI_NR                        
										       ,?             ----SUBSYS_ART_NR                  
										       ,0            ----SOLL_MENGE_1                   
										       ,0             ----SOLL_MENGE_2                   
										       ,0             ----SOLL_MENGE_3                   
										       ,0             ----SOLL_MENGE_4                   
										       ,?              ----AKT_MENGE_1                    
										       ,?             ----AKT_MENGE_2                    
										       ,?             ----AKT_MENGE_3                    
										       ,?             ----AKT_MENGE_4                    
										       ,null          ----LETZTE_GES_MENGE               
										       ,0             ----MARKT_BESTELL_POS_1            
										       ,0             ----MARKT_BESTELL_POS_2            
										       ,0             ----MARKT_BESTELL_POS_3            
										       ,0             ----MARKT_BESTELL_POS_4            
										       ,?             ----MARKT_BESTELL_NR_1             
										       ,?             ----MARKT_BESTELL_NR_2             
										       ,?             ----MARKT_BESTELL_NR_3             
										       ,?             ----MARKT_BESTELL_NR_4             
										       ,?             ----MIAB_MENGE                     
										       ,?             ----VIELFACH_KZ                    
										       ,0             ----GESPERRT                       
										       ,0             ----VERTEIL_KZ                     
										       ,?             ----STATUS                         
										       ,?             ----EXPORT_NUMMER                  
										       ,?             ----STATUS_EXPORT_STORE            
										       ,?             ----STATUS_EXPORT_MDLS             
										       ,?             ----ERST_PERS_NR                   
										       ,?             ----ERST_DAT                       
										       ,?             ----AEND_PERS_NR                   
										       ,?             ----LETZ_AEND_DAT                  
										       ,?             ----PROJEKTARTIKEL_XD_ID  
										       ,0             ----BESTELLUNG_ZUGEORDNET         
										       ,null          ----WA_MENGE                       
										       ,null          ----WA_BOX                         
										    )
						          """
						        
	val query4DistChildupdateTab=""" 
	  update ZB_BKZ_VERTEILUNG  set AKT_MENGE_1=? where 
	                           tid=?                                                 
												and ART_NR=?                       
												and VAR=?                            
						            and GEBI_NR=?
	  """
						        /* Query to get the TID of ZB_BESTELLUNG table*/
  val query4TID = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"

  /* Query to get the sales line id by giving the sales line number */
  val sqlToFetchProjVlXdId = """
      select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
    where b.PROJEKT_XD_ID = ?
    and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
    and b.status != '""" + "CLO" + """'
    """
    
/*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToFetchExistingTID = """
      select tid as tid 
      from  zb_bestellung zb
    where 1=1 
    and trunc(bestell_dat) = ?
    and trunc(liefer_dat)  = ?
    and lager_lief_nr      = ? 
    and hier_lfd           = ?
    and projekt_vl_xd_id   = ?
      and zb.bestell_typ     = ?
      and ERST_PERS_NR ='OBUSERVICE'
    """
  
  /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToFetchExistingTIDstas = """
      select tid as tid 
      from  zb_bestellung zb
    where 1=1 
    and trunc(bestell_dat) = ?
    and trunc(liefer_dat)  = ?
    and lager_lief_nr      = ? 
    and hier_lfd           = ?
    and projekt_vl_xd_id   = ?
      and zb.bestell_typ     = ?
    """
  
  /*query to get the existing projektartikel_xd_id for the store of the same distribution delivery Day */
  val sqlToFetchprojektartikelxdid="""
    select projektartikel_xd_id from ZB_PROJEKTARTIKEL_XD where 
      projekt_xd_id=? 
      and art_nr=?
    """  
  
  
  
 
  /* query to get eksg_xd_id */
 val geteksgid=""" 
     select eksg_xd_id from NWE.ZB_EKSG_XD where EKSG = ?
   """
 
 /* Query to get the markt_best_temp_xd_id of zb_t_markt_best_temp_xd table*/	
  var parentIdQuery = "SELECT HBW_SEQ01.NEXTVAL as id FROM dual"   

    /* Query to get the markt_best_temp_art_xd_id of zb_t_markt_best_temp_art_xd table*/	
  var childIdQuery = "SELECT HBX_SEQ01.NEXTVAL as id FROM dual"  
  
 def getInsertSTASQuery()= {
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
    
    
  
 /*query to check the existing ChildRecord for the tid,article,var,gebi and given store */
  val sqlToCheckExistingChildRecord = """
      select *from zb_bestellung a, ZB_BKZ_VERTEILUNG b
      where a.tid=b.tid
      and b.tid=?
      and b.art_nr=?
      and b.var=?
      and b.gebi_nr=?
      and a.hier_lfd=?
    """
 
    

}

 