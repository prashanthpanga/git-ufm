package net.metrosystems.ufm.common.util.articlesearch.entity

import java.sql.ResultSet
import java.sql.SQLException
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.util.articlesearch.ArtSearchUtil
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.ufm.common.util.articlesearch.ArtSearchUtil._
import java.sql.Connection
import java.sql.PreparedStatement
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.project.entity.ProjectEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import java.util.Date
import net.metrosystems.ufm.supplierassignment.entity.SAFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.SASelFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.SAReadGlue
import net.metrosystems.ufm.common.util.UFMUtils
import org.joda.time.DateMidnight
import net.metrosystems.ufm.preordering.entity.PreOrderEntity
import net.metrosystems.ufm.preordering.entity.PreOrderSelFilterEntity
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions._
import java.math.BigDecimal
import net.metrosystems.ufm.preordering.entity.PreOrderArticleEntity

/**
 * A glue class which to give the result values based on the search criteria.
 */
class ArtSearchGlue(filterEnty: ArtFilterEntity) extends DBGlue[ArtResultEntity] {

  log.debug("call ArticleSearchGlue")

  def defaultMapping = (rs: ResultSet) => ArtResultEntity(rs.getInt("sg_nr"), rs.getInt("art_nr"),
    rs.getString("art_bez"),
    rs.getString("sorten_text"),
    rs.getString("groessen_text"),
    rs.getInt("var"),
    rs.getInt("gebi_nr"))
    
  /*def bbxdMapping = (rs: ResultSet) => ArtResultEntity(rs.getInt("sg_nr"), rs.getInt("art_nr"),
    rs.getString("art_bez"),
    rs.getString("sorten_text"),
    rs.getInt("var"),
    rs.getInt("gebi_nr"))*/
    
    
    
  def avg_defaultMapping = (rs: ResultSet) => {
    val enty = PreOrderArticleEntity(rs.getInt("ART_NR"),
      rs.getInt("VAR"),
      rs.getInt("EK_GEBI_NR"),
      "",
      new BigDecimal(rs.getFloat("SPECIAL_PRICE")),
      new BigDecimal(rs.getFloat("BUYING_PRICE")),
      rs.getString("COMMENTS"),
      rs.getInt("TARGET_QTY"),false,rs.getInt("SupNo"))
    enty.pro_art_xd_id = rs.getInt("PROJEKTARTIKEL_XD_ID")
    enty.proj_xd_id = rs.getInt("PROJEKT_XD_ID")
    enty.pro_id = rs.getLong("PREORD_ID")
    enty.pro_avg_id = rs.getLong("PREORD_AVG_ID")
    enty.storeGroupID = Option(rs.getInt("STORE_GRP_ID"))
    enty.BUC = rs.getInt("BUC")
    enty
  }

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: ArtResultEntity) = {}
  def update(entity: ArtResultEntity) = {}
  def loadAll = _load("", Nil)

  val searchUtil = new ArtSearchUtil(filterEnty)

  /**
   * To get the result values based on the given search criteria.
   */
  def getResults() = {
    val con = RootApp.datasource.getConnection()
    var result = ListBuffer[ArtResultEntity]()

    try {
      con.setAutoCommit(false)

      filterEnty.searhParent match {
        case OMScreen_SO   => loadSOResult(result, con)
        case OMScreen_SD   => loadSDResult(result, con)
        case (OMScreen_RU | OMScreen_BBXD)   => loadBBXDRUResult(result, con)
       // case OMScreen_BBXD => loadBBXDResult(result, con)	
          
        case ProArtScreen => loadproArts(result, con)
        case SuppAssignScreen => loadSAArts(result, con)
        case PreOrderingScreenEnum => loadPreOrderResult(result, con)
        case _ => log.error("The required query for a given parent:" + filterEnty.searhParent + " is not found")
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getResults for a given filter criteria is failed:" ,sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("getResults for a given filter criteria is failed:" ,e)
        throw e
      }
    } finally {
      con.commit()
      if (con != null) con.close()
    } //end of try    

    result.toList
  } //end of getResults

  /**
   * To load the results for OMSO
   */
  def loadSOResult(result: ListBuffer[ArtResultEntity], con: Connection) = {
    val ordEnty = filterEnty.parentParam.get.asInstanceOf[OMSOOrderEntity]
    log.info("Article search, selected order supplier no and delivery day:" + ordEnty.suppNo + "," + ordEnty.delDay)

        /* IM20837913 to make sure adding articles of the project for which stock order was created*/
    var mdArtsAll = searchUtil.getMDArts( Option(new Date()),true,ordEnty.projectId )

    /* If articles are already exists in the selected order, remove it.*/
    var existArts = ordEnty.articles.filter(_.artStatus != STATUS_DEL).map(_.avg)
    log.debug("Existing art list:" + existArts)
    var mdArts = mdArtsAll.filter(ele => !(existArts.contains(ele.avg)))
    log.debug("After filter with existing arts:" + mdArts.map(_.avg))

    result.++=(searchUtil.applySupplierFilter(mdArts, (ordEnty.tid, ordEnty.suppNo), Option(con), searchUtil.ordNoFilter_SO))

    searchUtil.setBUBP(result, ordEnty, con)
    log.debug("filtered art list:" + result.map(_.avg))
    
    /* ITG 156006- STOC - Check activation for WH  */
    searchUtil.setArtDCSperrStatus(result, ordEnty, con)
    
    
  }
  
  
   /**
   * To load the results for PreOrdering Screen
   */
  
    def loadPreOrderResult(result: ListBuffer[ArtResultEntity], con: Connection): Unit = {
    /** Get the In Memory Article Information */
      val proEnty = filterEnty.parentParam.get.asInstanceOf[PreOrderSelFilterEntity]
    var mdArts = ListBuffer[ArtResultEntity]()
      /* IM20837913 to make sure adding articles of the project for which stock order was created*/
    try{
    var  mdArtsAll = searchUtil.getMDArts( Option(proEnty.SalesDateValidFrom),if(proEnty.projektID!=0)true else false ,proEnty.projektID)
    /* If articles are already exists in the selected order, remove it.*/
    //var existArts = ordEnty.articles.filter(_.artStatus != STATUS_DEL).map(_.avg)
    var existArts =  findAVGProjectLisByPro_Idt(proEnty.execId).map(_.avg)
    log.debug("Existing art list:" + existArts)
    var mdArts = mdArtsAll.filter(ele => !(existArts.contains(ele.avg)))
    log.debug("After filter with existing arts:" + mdArts.map(_.avg))
    result.++=(mdArts)
    }
    catch {
      case e: Exception => {
        log.debug(" In Memory Article  Failed:" + e)
        throw new Exception("  In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArts.size)

  } //end of getMDArticleList

  /**
   * To load the results for OMSO
   */
  def loadSDResult(result: ListBuffer[ArtResultEntity], con: Connection): Unit = {
    var artResult = ListBuffer[ArtResultEntity]()
    
    /* Get the filter entity which was set in main screen. */
    val omFilterEnty = filterEnty.parentParam.get.asInstanceOf[OMFilterEntity]
    
    /**Load all valid article form In memory*/
    var mdArtsAll = searchUtil.getMDArts()
    
    /**Load all valid article form Data base
    artResult.++=(getNewArts(con))*/
    
    val newArts = getNewArts(con)
    /* Get the art, dc, st info from in memory data */
    val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap()
    newArts.foreach(newArt => {
      /*get the list of article/dc/store relation for the each matching distributed article */
      val liSt4ArtDc = artDcStInfoMap.filter(ele => ele.avg == newArt.avg && ele.dcId == omFilterEnty.dcNo.toInt)
      if(liSt4ArtDc.nonEmpty) artResult.+=(newArt)
    })

   
    if (!artResult.isEmpty) {
      log.debug("Start setArticleInfo ...")
      searchUtil.setArticleAddtionalInfo(artResult, mdArtsAll, con)
      log.debug("After setArticleInfo ...")

      log.debug("Start applyFilter4SD ...")
      result.++=(searchUtil.applyFilter4ArtResEnty(filterEnty, artResult))
      log.debug("Start applyFilter4SD ...")
    }
  }
    
  /**
   * To load the results for OMRush and BBXD Orders.
   */
  def loadBBXDRUResult(result: ListBuffer[ArtResultEntity], con: Connection) = {
    val omxdArtEnty = filterEnty.parentParam.get.asInstanceOf[OMXDArticleEntity]
    //    var mdArtsAll = searchUtil.getMDArts()
	  var artInfo = getNewArtInfo(con)
    var mdArtsAll = searchUtil.getMDArts( Option(new Date()),true,artInfo._1)
    result.++=(searchUtil.applySupplierFilter(mdArtsAll, (artInfo._2, artInfo._3), Option(con), searchUtil.ordNrFilter_RUSH))
    result.foreach(ele => ele.tid_=(omxdArtEnty.tid))
    log.debug("filtered art list:" + result.map(_.avg))
    result
  }
  
  /**
   * To load the results for OMRush Orders, this will intern call loadSOResult
   */
/*  def loadBBXDResult(result: ListBuffer[ArtResultEntity], con: Connection) = {
    val omxdArtEnty = filterEnty.parentParam.get.asInstanceOf[OMXDArticleEntity]
    log.info("About to request MD articles for date:" + filterEnty.dt)
    result.++=(getBBXDArticles(omxdArtEnty, searchUtil.getMDArts(Some(filterEnty.dt)), con))
    result.foreach(ele => ele.tid_=(omxdArtEnty.tid))
    log.debug("filtered art list:" + result.map(_.avg))
    result
  }*/

  /** 
   * Get additional articles which are available for new distribution in OMXD Screen
   */
  private def getNewArtInfo(con: Connection): (Int,Int,Int) = {
    var result = ListBuffer[ArtResultEntity]()
    var prst: PreparedStatement = null
    var projectId = 0
    var tid = 0
    var liefNr = 0
        
    try {
      val query4artInfo = """select projekt_xd_id as projectId, 
                              tid as tid , 
                              lief_nr as supplier
                              from zb_bestellung where bestell_nr = ?"""
     // log.debug(" getNewArts()=>query4New in Article search:" + query4New)
      prst = con.prepareStatement(query4artInfo.toString())
      prst.setString(1, filterEnty.selOrdNo)
      val rs = prst.executeQuery()
      
      if(rs.next()){
         projectId = rs.getInt("projectId")
         tid = rs.getInt("tid")
         liefNr = rs.getInt("supplier")
      }
      if (rs != null) rs.close()
    } catch {
      case e: Exception => {
        log.error(" getNewArtInfo() operation is failed in Article search:" ,e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
    } //end of try  
    (projectId,tid,liefNr)
  }
  
  /** 
   * Get all the articles which are available for new distribution
   */
  private def getNewArts(con: Connection): ListBuffer[ArtResultEntity] = {
    var result = ListBuffer[ArtResultEntity]()
    var prst: PreparedStatement = null
    try {
      val query4New = qry4FreshDistArticles + filterEnty.getWhereClause()
      log.debug(" getNewArts()=>query4New in Article search:" + query4New)
      prst = con.prepareStatement(query4New.toString())
      val rs = prst.executeQuery()
      while (rs.next()) {
        //sg no,art desc,sorting text
        val entity = ArtResultEntity(0, rs.getInt("artNo"), "", "", "", rs.getInt("varNo"), rs.getInt("gebiNo"), rs.getInt("subSysNo"), rs.getInt("projArtId"), rs.getFloat("ufmPrice"), false, rs.getInt("tid"))
        entity.ordNo_=(rs.getInt("ordNo"))
        result.append(entity)
      } // end of while loop
      if (rs != null) rs.close()
    } catch {
      case e: Exception => {
        log.error(" getNewArts() operation is failed in Article search:" ,e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
    } //end of try	
    result
  } // getNewArts	

def loadproArts(result: ListBuffer[ArtResultEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    val proEnty = filterEnty.parentParam.get.asInstanceOf[ProjectEntity]
    
    try {
      val qry4ArtView = searchUtil.proArtQry + filterEnty.getWhereClause
      log.debug(" loadproArts()=> query4ProArt in Article search :" + qry4ArtView)
      val validFrom = if(proEnty.validFrom.before(DateUtil.getNextDayDate()))DateUtil.getNextDayDate() else proEnty.validFrom
      prst = con.prepareStatement(qry4ArtView.toString())
      prst.setDate(1, DateUtil.toSqlDate(validFrom))
      prst.setDate(2, DateUtil.toSqlDate(validFrom))
      prst.setDate(3, DateUtil.toSqlDate(validFrom))
      prst.setDate(4, DateUtil.toSqlDate(validFrom))
      prst.setDate(5, DateUtil.toSqlDate(validFrom))
      prst.setDate(6, DateUtil.toSqlDate(validFrom))
      prst.setDate(7, DateUtil.toSqlDate(validFrom))
      prst.setDate(8, DateUtil.toSqlDate(proEnty.validUntil))
      prst.setDate(9, DateUtil.toSqlDate(validFrom))
      prst.setDate(10, DateUtil.toSqlDate(proEnty.validUntil))
      prst.setDate(11, DateUtil.toSqlDate(validFrom))
      prst.setDate(12, DateUtil.toSqlDate(proEnty.validUntil))
      /**Get all articles from article view*/
      rs = prst.executeQuery()
      
      while (rs.next) {
        val entity = ArtResultEntity(
        		rs.getInt("sortNo"), rs.getInt("artNo"), rs.getString("artDesc"),  
        		rs.getString("sorttext"), rs.getString("sizetext"), rs.getInt("var"), 
        		rs.getInt("gebiNo"),rs.getInt("subsys"), 0, 0f, false)
   		entity.palFact_=(rs.getString("palfact"))
        entity.cbb_=(rs.getInt("content_bundle"))
        
        result.+=(entity)
      }
    } catch {
      case e: Exception => {
        log.error(" loadproArts() operation is failed in Article search:" ,e)
      }
    } finally {
      if (prst != null) prst.close()
      if (rs != null) rs.close()
    }
  }
 


 



  
   
 def loadSAArts(result: ListBuffer[ArtResultEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    val proArtIdList = ListBuffer[Long]()
    var tempResult = ListBuffer[ArtResultEntity]()
    val saSelEnty = filterEnty.parentParam.get.asInstanceOf[SASelFilterEntity]
    try {
      val mdArtList = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(DateUtil.getDate(saSelEnty.deliveryDaySID)).values.toList).filter(_.eksg == saSelEnty.puar).filter(_.projId == saSelEnty.projektID)
      val qry4ArtView = searchUtil.saArtQry

      log.debug(" loadSAArts()=> qry4SAArtView in Article search :" + qry4ArtView)
      prst = con.prepareStatement(qry4ArtView.toString())
      prst.setLong(1, saSelEnty.projektID)
      prst.setDate(2, DateUtil.toSqlDate(saSelEnty.orderDay))
      prst.setDate(3, DateUtil.toSqlDate(saSelEnty.deliveryDaySID))
      prst.setInt(4, saSelEnty.cutOffTime.toInt)
      /**Get all articles from article view*/
      rs = prst.executeQuery()
      while (rs.next) {
        proArtIdList.+=(rs.getInt("projArtId"))
      }
      mdArtList.foreach(ele => {
        var isAdded = false
        proArtIdList.foreach(proArtId => if (ele.projektartikelId == proArtId) isAdded = true)
        if (!isAdded) {
          val artResultEntity = ArtResultEntity(ele.sgNr, ele.artno, ele.articleDescription, ele.sortText, ele.sizeText, ele.varno, ele.gbno, ele.subSysNr, ele.projektartikelId, 0f, false)
          artResultEntity.cbb_=(ele.cntBundle)
          tempResult.+=(artResultEntity);
        }
      })
      if (filterEnty.sgNo != null && !filterEnty.sgNo.trim.equals("")) tempResult = getArtBsdOnSGNoSearch(UFMUtils.doSplit(filterEnty.sgNo), tempResult)
      if (filterEnty.artNo != null && !filterEnty.artNo.trim.equals("")) tempResult = getArtBsdOnArtNoSearch(UFMUtils.doSplit(filterEnty.artNo), tempResult)
      if (filterEnty.desc != null && !filterEnty.desc.trim.equals("")) tempResult = getArtBsdOnArtDescSearch(filterEnty.desc, tempResult)
      if (filterEnty.varNo != null && !filterEnty.varNo.trim.equals("")) tempResult = getArtBsdOnVarNoSearch(UFMUtils.doSplit(filterEnty.varNo), tempResult)
      result.++=(tempResult)
    } catch {
      case e: Exception => {
        log.error(" loadSAArts() operation is failed in Article search:" ,e)
      }
    } finally {
      if (prst != null) prst.close()
      if (rs != null) rs.close()
    }
    //result
  }
  /** Get the valid articles based on article description, search from MD */
  def getArtBsdOnArtDescSearch(artDesc: String, artMD: ListBuffer[ArtResultEntity]): ListBuffer[ArtResultEntity] = {
    var artResult = ListBuffer[ArtResultEntity]()

    /** Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /** Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => {
          if (ele.art_bez.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
            artResult.append(ele) // add to the list
          }

        })
      } else if (artDesc.trim().startsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele.art_bez.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })

      } else if (artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele.art_bez.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })

      } else {
        println("no % in desc")
        var descCriteria = artDesc
        artMD.foreach(ele => if (ele.art_bez.trim.equalsIgnoreCase(descCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } // end of else 

    } // end of "artDesc" null check
    artResult
  } //end of getArtBsdOnArtDescSearch

  /** Get the valid articles based on article numbers, search from MD */
  def getArtBsdOnArtNoSearch(artStr: String, artMD: ListBuffer[ArtResultEntity]): ListBuffer[ArtResultEntity] = {
    var artResult = ListBuffer[ArtResultEntity]()
    if (artStr != null && artStr.trim() != "") {
      var arrArtikel: Array[String] = if (artStr.contains(',')) artStr.split(',')
      else Array("")
      if (artStr.contains(',')) {
        arrArtikel = arrArtikel.distinct
        for (x <- arrArtikel) {
          if (UFMUtils.checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.art_no == x.toInt) {
              artResult += (ele) // add to the List
            })
          }
        }
      } else {
        if (UFMUtils.checkIfNumber(artStr)) {
          artMD.foreach(ele => {
            if (ele.art_no == artStr.toInt) {
              artResult += (ele) // add to the List
            }
          })
        }
      }
    }
    artResult
  } //end of getArtBsdOnArtNocSearch

  /** Get the valid articles based on SG numbers, search from MD */
  def getArtBsdOnSGNoSearch(artStr: String, artMD: ListBuffer[ArtResultEntity]): ListBuffer[ArtResultEntity] = {
    var artResult = ListBuffer[ArtResultEntity]()
    if (artStr != null && artStr.trim() != "") {
      var arrArtikel: Array[String] = if (artStr.contains(',')) artStr.split(',')
      else Array("")
      if (artStr.contains(',')) {
        arrArtikel = arrArtikel.distinct
        for (x <- arrArtikel) {
          if (UFMUtils.checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.sg_no == x.toInt) {
              artResult += (ele) // add to the List
            })
          }
        }
      } else {
        if (UFMUtils.checkIfNumber(artStr)) {
          artMD.foreach(ele => {
            if (ele.sg_no == artStr.toInt) {
              artResult += (ele) // add to the List
            }
          })
        }
      }
    }
    artResult
  } //end of getArtBsdOnSGNoSearch
  /** Get the valid articles based on Var numbers, search from MD */
  def getArtBsdOnVarNoSearch(artStr: String, artMD: ListBuffer[ArtResultEntity]): ListBuffer[ArtResultEntity] = {
    var artResult = ListBuffer[ArtResultEntity]()
    if (artStr != null && artStr.trim() != "") {
      var arrArtikel: Array[String] = if (artStr.contains(',')) artStr.split(',')
      else Array("")
      if (artStr.contains(',')) {
        arrArtikel = arrArtikel.distinct
        for (x <- arrArtikel) {
          if (UFMUtils.checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.varnr == x.toInt) {
              artResult += (ele) // add to the List
            })
          }
        }
      } else {
        if (UFMUtils.checkIfNumber(artStr)) {
          artMD.foreach(ele => {
            if (ele.varnr == artStr.toInt) {
              artResult += (ele) // add to the List
            }
          })
        }
      }
    }
    artResult
  } //end of getArtBsdOnVarNoSearch

  /**
   * Get all the articles which are available for given tid for BBXD
   *  var sg_no: Int
   * , var art_no: Int
   * , var art_bez: String
   * , var sorten_text: String
   * , var varnr: Int
   * , var gebi_nr: Int
   * , var subSysNo:Int    = 0
   * , var projArtId:Int   = 0
   * , var bubp:BigDecimal = 0
   * , var selected: Boolean = false
   * , var tid: Long = -1
   */
  private def getBBXDArticles(selArtEnty:OMXDArticleEntity, mdArts: ListBuffer[ArtResultEntity], con: Connection): ListBuffer[ArtResultEntity] = {
    var result = ListBuffer[ArtResultEntity]()

    /* Helper function to get the required Option[ArtResultEntity] */
    val loadBBXDFunc = (avg: ArtVarGeb, mdArts: ListBuffer[ArtResultEntity]) => {
      var result: Option[ArtResultEntity] = None
      (mdArts.filter(_.avg == avg).headOption) match {
        case Some(artResEnty) => {
          result = Some(artResEnty) //Some(ArtResultEntity(0, avg.artNo, artResEnty.art_bez, "", avg.varNo, avg.gebNo, artResEnty.subSysNo, artResEnty.projArtId, artResEnty.bubp, false, -1))
        }
        case None => {
          /* Article is not existing in MD */
          log.error("Article is not existing in MD:" + avg)
          //result = getArtAddlInfo(avg, con) 
        }
      }
      result
    } //end of loadBBXDFunc

    var prst: PreparedStatement = null
    try {
      log.debug(" getBBXDArticles tid: " + selArtEnty.tid + "   Query: " + ordNrFilter_BBXD)
      prst = con.prepareStatement(ordNrFilter_BBXD.toString())

      /* Set the ord tid as tid_lief to the qry */
      prst.setLong(1, selArtEnty.tid); prst.setLong(2, selArtEnty.tid)

      val rs = prst.executeQuery()
      while (rs.next()) {
        loadBBXDFunc(ArtVarGeb(rs.getInt("artNo"), rs.getInt("varNo"), rs.getInt("gebiNo")), mdArts) match {
          case Some(artResultEnty) => result.append(artResultEnty)
          case None => /* Nothing to do */
        }
      } // end of while loop
      if (rs != null) rs.close()
    } catch {
      case e: Exception => {
        log.error(" getBBXDArticles operation is failed in Article search:" ,e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
    } //end of try	
    result
  } // getNewArts

  /**
   * To get the articles which are not in MD.
   */
  def getArtAddlInfo(avg: ArtVarGeb, con: Connection): Option[ArtResultEntity] = {
    var result: Option[ArtResultEntity] = None
    var prst: PreparedStatement = null
    try {
      prst = con.prepareStatement(artInfoQry.toString())

      prst.setInt(1, RootApp.vl_HierLfd)
      prst.setInt(2, avg.artNo)
      prst.setInt(3, avg.varNo)
      prst.setInt(4, avg.gebNo)

      val rs = prst.executeQuery()
      while (rs.next()) {
        val artDesc = rs.getString("artDesc")
        val content_bundle = rs.getInt("content_bundle")
        val sgNr = rs.getInt("sgNr")
        val subsys = rs.getInt("subsys")
        val sorttext = rs.getString("sorttext")
        val sizetext = rs.getString("sizetext")

        result = Some(ArtResultEntity(0, avg.artNo, artDesc, sorttext, sizetext, avg.varNo, avg.gebNo, subsys, -1, -1, false, -1))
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

    result
  }
  
  
   /** This method is used to get all project entity's form DB */
  def findAVGProjectLisByPro_Idt(pro_Id:Long): ListBuffer[PreOrderArticleEntity] = {
    var result = ListBuffer[PreOrderArticleEntity]()
    val qryForProjects = getAVGListById(pro_Id.toString)
    log.debug("findProjectList using status:" + qryForProjects)
    val bffer=(_loadUntyped(qryForProjects, Nil, avg_defaultMapping)).map(ele=>ele.asInstanceOf[PreOrderArticleEntity])
    result = result.++=(bffer.map { ele =>ele.ArtStatus="ADD";ele })   
    result
  } //end of findProjectList
  
 /**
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
	  				"""
  
  /** 
   * Existing BBXD articles
   */  
  val ordNrFilter_BBXD = """   select distinct 
                                     zbv.art_nr  as artNo,
                                     zbv.var     as varNo,
                                     zbv.gebi_nr as gebiNo 
								from zb_bkz_verteilung zbv								                
								 where 1=1
                                and ( zbv.akt_menge_1 +zbv.akt_menge_2+zbv.akt_menge_3+zbv.akt_menge_4) = 0 
                                and  ( zbv.status_export_mdls = '"""+STATUS_NEW+"""' or   zbv.status= '"""+STATUS_DEL+"""' )
                                and zbv.tid_lief = ? 
                                and not exists ( select  1 from zb_bkz_verteilung a
                                                where 1=1
                                                and zbv.art_nr    = a.art_nr
                                                and zbv.var       = a.var
                                                and zbv.gebi_nr   = a.gebi_nr
                                               and  ( a.status_export_mdls = '"""+STATUS_EXP+"""'
                                                        and  ( a.status!= '"""+STATUS_DEL+"""' or a.status is null  ) 
                                               
                                                  ) 
                                            
                                                and a.tid_lief = ?
                                              )								                
					 """  

  /* Query to get the stock details of a DC */
  val qry4FreshDistArticles = """
    
		  		select  		
		  					zlb.art_nr                  as artNo
						    ,zlb.var                    as varNo
						    ,zlb.gebi_nr                as gebiNo
						    ,zlb.subsys_art_nr          as subSysNo
						    ,zlb.ek_preis_eur           as ufmPrice
						    ,zlb.bestell_nr             as ordNo
						    ,zlb.projektartikel_xd_id   as projArtId
						    ,zb.projekt_xd_id           as projectId
                            ,zlb.tid                    as tid 
    
					from 
						  zb_bestellung zb
						, zb_lief_bestellung zlb
		  				where 1=1 
					    and not exists (  select 1 from  zb_bkz_verteilung zbv 
					             		  where 1=1 
					             		  and zbv.tid_lief= zlb.tid 
					             		  and zbv.projektartikel_xd_id = zlb.projektartikel_xd_id  ) 
    
					    and zb.bestell_status   =  'EXP' 
					    and zb.bestell_typ      =  'STOC'
					    and ( zlb.artikel_status != 'CLO'  or zlb.artikel_status is null  )
					    and zb.tid =zlb.tid     
					  	and nvl( decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) ,0) >0 		                             
				"""

  /**
   * To know whether the given article exists in the given list.
   * @return true if exists otherwise false.
   */
  val isExists = (artResEnty: ArtResultEntity, avgLi: ListBuffer[ArtVarGeb]) => { avgLi.contains(artResEnty.avg) }
  
  
  
  
   def  getAVGListById(id:String)="""
   select distinct  AVG.PREORD_AVG_ID,
  AVG.PREORD_ID,
  AVG.ART_NR,AVG.VAR,AVG.EK_GEBI_NR
  ,AVG.PROJEKTARTIKEL_XD_ID,AVG.PROJEKT_XD_ID,AVG.STORE_GRP_ID,AVG.SPECIAL_PRICE,AVG.BUYING_PRICE,AVG.COMMENTS,
  AVG.TARGET_QTY,gebi1.gebi as BUC 
  ,AVG.PREFERRED_LIEF_NR as SupNo
  from ZB_PRE_ORDER_AVG AVG, ma_gebinde gebi1 
  where avg.art_nr=gebi1.art_nr and avg.ek_gebi_nr=gebi1.gebi_nr
  and PREORD_ID= """+id+""

  /**
   * OM filter query, currently not in use as the data is fetched from in memory data.
   */
/*  var omFilterQuery = """select art_nr, art_bez, sorten_text, var, gebi_nr
					from zb_artikel_view av
					where sysdate between maj_gueltig_ab and maj_gueltig_bis
					and sysdate between max_gueltig_ab and max_gueltig_bis
					and sysdate between mam_gueltig_ab and mam_gueltig_bis"""
*/}