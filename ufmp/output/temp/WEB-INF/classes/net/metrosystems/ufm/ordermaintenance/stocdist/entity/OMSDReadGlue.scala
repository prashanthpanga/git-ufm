package net.metrosystems.ufm.ordermaintenance.stocdist.entity

import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.math.BigDecimal.double2bigDecimal
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import net.metrosystems.base.persistence.DBGlue
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import java.sql.CallableStatement
import net.metrosystems.ufm.common.util.ArticleAdditionalInfoUtil
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.ordermaintenance.entity.OMUtilGlue
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.stockassignment.entity.SplitEntity
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import java.util.Calendar
import java.util.concurrent.TimeUnit
import net.metrosystems.base.util.UFMLogger
import OMSDReadGlue.log

object OMSDReadGlue {
  val log = UFMLogger.namedLog(classOf[OMSDReadGlue].getCanonicalName()) 
}

/**
 * Glue class, for OrderManintenance read operations.
 */
@serializable
class OMSDReadGlue(filterEnty: Option[OMFilterEntity]) extends DBGlue[OMSDFlatEntity] {
  def defaultMapping = (rs: ResultSet) => {
    var phyQty = Option(rs.getFloat("phyQty"))
    
    if (rs.wasNull()) phyQty = None 
     

    new OMSDFlatEntity(
      rs.getInt("artNo"), rs.getInt("varNo"), rs.getInt("gebiNo"), rs.getInt("subSysNo"), rs.getInt("dcNo")
      , rs.getFloat("moq"), rs.getBoolean("ordFactor"), rs.getFloat("ufmPrice"), rs.getLong("ordNo"), rs.getString("distOrdStatus"),rs.getString("distUpdStatus")
      , rs.getDate("stocOrdDay"), rs.getDate("stocDelDay"), rs.getDate("distDelDay"), rs.getDate("distOrdDay"),rs.getInt("suppNo"),rs.getString("suppName"),phyQty, rs.getFloat("ordQty"), rs.getFloat("distQty")
      , rs.getFloat("akt_menge_1"), rs.getFloat("akt_menge_2"), rs.getFloat("akt_menge_3"), rs.getFloat("akt_menge_4")
      , rs.getInt("projArtId"),  rs.getLong("salesOrdNr1"),rs.getFloat("orgAssQty"), rs.getInt("expNr"),rs.getLong("legacyid")  , rs.getInt("stHiefLfd"), rs.getLong("tid"), rs.getLong("tid_lief")  , rs.getInt("projectVLId") , rs.getLong("projId"),rs.getDate("oldDistDelDay") ,rs.getString("distBestellTyp") ,rs.getString("artStatus")  , if(rs.getInt("IBC_KZ")==1)true else false)

  } // end of  defaultMapping() 

  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: OMSDFlatEntity) = {}

  val sdCUDGlue = new OMSDCUDGlue()
  /*QC20275:Performance Improvement */
  val  eksgProjVLIds = getEksgProjVLIdInfo

  def transformEntites(orderEntites: ListBuffer[OMSDArticleEntity]) = {
    val orderArtEntites = ListBuffer[OMSDArticleOrderEntity]()

    orderEntites.groupBy(_.avg).map { ele =>
      {
        var ordStMap: scala.collection.immutable.HashMap[Long, ListBuffer[SplitEntity]] = new scala.collection.immutable.HashMap()
        val orderEntity = ele._2.head

        def stEntityToSplitEntity(orderNr: Long, stEntites: ListBuffer[OMSDStoreEntity]) = {
          ordStMap.+=(orderNr -> stEntites.map(ele => SplitEntity(ele.hier_lfd, ele.distQty1, ele.distQty2, ele.distQty3, ele.distQty4, 0, ele.tid_lief.toInt)))
        }
        ele._2.foreach(ele => {stEntityToSplitEntity(ele.ordNo, ele._stores);ele.artSelect = filterEnty.get.artSelect })
        val entity = OMSDArticleOrderEntity(orderEntity.sgNr, orderEntity.art, orderEntity.variant, orderEntity.gebi, 0f, 0, orderEntity.moq, orderEntity.ordFactor, orderEntity.distDelDay, orderEntity.distOrdDay,
          Some(0f), 0f, 0f, orderEntity.projArtId, ele._2.sortBy(_.stocDelDay), ordStMap)
          entity.evaluateCalcFields
          entity.artDesc_=(orderEntity.artDesc)
          entity.sizeText = orderEntity.sizeText
          entity.sortText = orderEntity.sortText
          entity.subSysNo = orderEntity.subSysNo
          entity.cbb =orderEntity.cbb
          entity.sgNr = orderEntity.sgNr
          entity.merchGrp= orderEntity.merchGrp
          entity.artBlockingCode = orderEntity.artBlockingCode
           entity._packingType=orderEntity._packingType
          entity.availQty = orderEntity.availQty
          entity.projId=orderEntity.projId
          entity.remQty = ele._2.foldLeft(0f)(_ + _.remQty)
          entity.kgPiece=orderEntity.kgPiece
          entity.setIBCheck_=(orderEntity.getIBCheck)
        orderArtEntites.+=(entity)

      }
    }
    orderArtEntites
  }
  
  /*get the article to display in UI as Article-Order lines format */
  def getOrdersForArticle(artEnty: OMSDArticleOrderEntity= null): ListBuffer[OMSDArticleOrderEntity] = {
    var orderArtEntites = ListBuffer[OMSDArticleOrderEntity]()
    try {
      val artList = if(artEnty != null ) getArticles(artEnty.projArtId) else getArticles()
       orderArtEntites.++=(transformEntites(artList))
    
    } catch {
      case e: Exception => {
        log.error(" OMSDReadGlue() => getOrdersForArticle() operation is failed:" ,e)
        throw e
      }
    }
    orderArtEntites
  } // end of getArticles

  
  /*get the article to display in UI */
  def getArticles(projArtId:Int= -1): ListBuffer[OMSDArticleEntity] = {
    val con = RootApp.datasource.getConnection()
    var lbExpDistArt = new ListBuffer[OMSDArticleEntity]
    try {
       con.setAutoCommit(false)
       log.info(s"${RootAppConstants.TRANS_BEGIN} OMSD getArticles process  started."); val startTime = getLogTime
       lbExpDistArt = if (filterEnty != None && filterEnty.get.isNewDist) getFreshArticles( con,projArtId)
    		   		  else getDistArticles(con)
       log.info(s"${RootAppConstants.TRANS_END} OMSD getArticles process ended."+ getLogDuration(startTime))
    		   		  
    	ArticleAdditionalInfoUtil.setOMArtAddlInfo(lbExpDistArt,con)    		   		  
    	 //debugInfo(lbExpDistArt)

        /* Commit the total transaction */
        con.commit()
        log.info("End getArticles")
    
    } catch {
      case e: Exception => {
        log.error(" OMSDReadGlue() => getArticles() operation is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try	  
    lbExpDistArt
  } // end of getArticles

  /* load puar and its project vl ids */
  def getEksgProjVLIdInfo: ListBuffer[(Int, Int)] = {
    var result = new ListBuffer[(Int, Int)]
    val con = RootApp.datasource.getConnection()
    var prst: PreparedStatement = null
    try {
      /*get the project vl id for project id*/
      val qry4projVLIDOfEKSG = """
						      select  eksg as puar,zpv.PROJEKT_VL_XD_ID   as projVLId 
							 from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp ,zb_eksg_xd ze 
							 where  zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID  
							 and zp.status != 'CLO'
							 and zp.eksg_xd_id = ze.eksg_xd_id 
    						"""
      log.debug(" qry4projVLIDOfEKSG " + qry4projVLIDOfEKSG)
      prst = con.prepareStatement(qry4projVLIDOfEKSG.toString())
      val rs = prst.executeQuery()
      while (rs.next()) { result.append((rs.getInt("puar"), rs.getInt("projVLId"))) } // end of while loop
      if (rs != null) rs.close()
    } catch {
      case e: Exception => {
        log.error(" OMSDReadGlue() => getArticles() operation is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (prst != null) prst.close()
      if (con != null) con.close()
    } //end of try	  
    result
  } // end of  getEksgProjVLIdInfo   
  
  /**
   * Prepare the EXP/EPR  distributed  article list 
   */
  private def getDistArticles( con:Connection): ListBuffer[OMSDArticleEntity] = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMSD getDistArticles process started.")
    var lbExpDistArt = new ListBuffer[OMSDArticleEntity]
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    try {
      if (filterEnty != None) {
        /* Get the In Memory Article Information */
        try {
          log.info("Start inmemory ...Call=>"); val startTime1 = getLogTime
          articleMD = RootApp.proxyMD.getArticleInfoMap(filterEnty.get.getDelDate)
          log.info("After inmemory ...Call=>"+ getLogDuration(startTime1))
        } catch {
          case e: Exception => {
            throw new Exception("  In memory data not loaded.Please contact Administrator...",e)
          }
        }
        /*get the already distributed articles which are in EPR and EXP status  */
        lbExpDistArt = getEXPEPRArticles()

        
        /*1EGT 189123 UFM article exchange  assortment  (de_mcc) : filter the closed article dist for display perpose */
        val lbCloDistArt = lbExpDistArt.filter(ele=>ele.artStatus.equals(RootAppConstants.STATUS_CLO)   )
        
        /*filter the article based on the stock order assortment */
        if (lbExpDistArt.size > 0) lbExpDistArt=filterArticles(lbExpDistArt.filter(_.artStatus!=STATUS_CLO), articleMD)    
        
        
        if(lbCloDistArt.size >0) lbExpDistArt.++=(lbCloDistArt)
        
        /*set the additional  article information */
        log.info("Start setArticleInfo ...Call=>"); val startTime2 = getLogTime
        if (lbExpDistArt.size > 0) setArticleInfo(lbExpDistArt, articleMD, con)
        log.info("After setArticleInfo ...Call=>"+ getLogDuration(startTime2))

        /*apply filter for sgNr,artDesc,subSysNr */
        if (lbExpDistArt.size > 0) lbExpDistArt = applyArtFilter(lbExpDistArt)
        
        /*set the additional  article information */
         if (lbExpDistArt.size > 0) buildArtDcStRelation(lbExpDistArt)
		
		    /*SET PACKINT TYPE INFORMATION*/
        log.info("Start setVAInfo ...Call=>"); val startTime5 = getLogTime
        if (lbExpDistArt.size > 0) setVAInfo(lbExpDistArt, con)
        log.info("After setVAInfo ...Call=>"+ getLogDuration(startTime5))   

        /*set the mms price 	 */
        log.info("Start setAvailQty ...Call=>"); val startTime6 = getLogTime
        if (lbExpDistArt.size > 0) setAvailQty(lbExpDistArt, con)
        log.info("After setAvailQty ...Call=>"+ getLogDuration(startTime6))

        
	 	/*
	 	 * set split information at store level and article level 
	 	 */
    /* split functionality is not used anywhere so removing it ...fr prod performance issue */    
	 /*	log.debug("Start setIsSplitAllowedAndMaxSplitInfo ...Call=>")

	 	if (lbExpDistArt.size > 0 ) setIsSplitAllowedAndMaxSplitInfo(lbExpDistArt,con )
	 	log.debug("End setIsSplitAllowedAndMaxSplitInfo ...  Call=>")	*/        

	 	
	 	/* set store  stock information 
	 	log.debug("Start setOpenStoreStock ...Call=>")
	 	if (lbExpDistArt.size > 0 ) setOpenStoreStock( lbExpDistArt,con )
	 	log.debug("End setOpenStoreStock ...  Call=>")
	 	*/
	 	
        
      } // end of  filterEnty != None
    } catch {
      case e: Exception => {
        log.error("getDistArticles() operation is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
	  log.info(s"${RootAppConstants.TRANS_END} OMSD getDistArticles process ended.")
    } //end of try	  
    lbExpDistArt
  } // end of getDistArticles

  val omArtFunc = (omfEnty: OMSDFlatEntity) => {
    val entity = OMSDArticleEntity(0, omfEnty.art, omfEnty.variant, omfEnty.gebi, omfEnty.ufmOrdPrice, omfEnty.ordNo, omfEnty.moq, omfEnty.ordFactor, omfEnty.distOrdStatus, omfEnty.stocOrdDay, omfEnty.stocDelDay, omfEnty.distDelDay, omfEnty.distOrdDay, omfEnty.suppNo, omfEnty.suppName, omfEnty.phyQty, omfEnty.ordQty, omfEnty.distQty, omfEnty.projArtId, omfEnty.tid_lief, omfEnty.expNr)
    entity.oldDistDelDay = (omfEnty.oldDistDelDay)
    entity.orgDistDelDay = (omfEnty.distDelDay)
    entity.distBestellTyp = (omfEnty.distBestellTyp)
    entity.artStatus = (omfEnty.artStatus)
    entity.setIBCheck_=(omfEnty.IBCcheck)
    entity
  }
  val omStFunc = (omfEnty: OMSDFlatEntity) => OMSDStoreEntity(0, "", 0,omfEnty.salesOrdNo, true, omfEnty.orgAssQty, omfEnty.distQty1, omfEnty.distQty2, omfEnty.distQty3, omfEnty.distQty4, omfEnty.legacyId, omfEnty.distUpdStatus, omfEnty.stHierLfd, omfEnty.tid, omfEnty.tid_lief,omfEnty.ordNo)
  val omArtWithStFunc = (omsdfEnty: OMSDArticleEntity, liFlatEnty: List[OMSDFlatEntity]) => { 
    omsdfEnty.stores_=(ListBuffer().++=:(liFlatEnty.map(omStFunc(_))))
    (liFlatEnty.headOption != None) match { case true => omsdfEnty.projId_=(liFlatEnty.head.projId); case _ => /**/} 
    omsdfEnty 
  }

  /*get the EPR/EXP status distributed articles */
  private def getEXPEPRArticles(projArtId:Int = -1): ListBuffer[OMSDArticleEntity] = {
    var lbExpDistArt = new ListBuffer[OMSDArticleEntity]
    log.info(s"${RootAppConstants.TRANS_BEGIN}  getEXPEPRArticles ...Call=>"); val startTime = getLogTime
    val qry4Exp = qry4DistArticles + filterEnty.get.getOMSDEXPDistWhereClause(projArtId = projArtId)
    log.debug(" getEXPEPRArticles() qry4Exp:=>" + qry4Exp)

    /*get all the flat order entities */
    var flatLb = _load(qry4Exp, Nil)
    log.debug ("getEXPEPRArticles => before  filter  flatLb size :"+flatLb.size)
    /* QC20275:Performance Imp   */
      val lbPuarVLIds = eksgProjVLIds.filter(_._1 == filterEnty.get.puar).map(_._2)
      log.debug("getEXPEPRArticles()=>  lbPuarVLIds size :"+lbPuarVLIds.size)
      
      flatLb = flatLb.filter(ele => lbPuarVLIds.contains(ele.projVLId))
      
      if (filterEnty.get.getAssortmentID  != 0l) {
         val VLID = RootApp.glue.executeQuery(qry4projVLID,List(filterEnty.get.getAssortmentID)).getOrElse("-1").toString().toLong
         flatLb = flatLb.filter(_.projVLId==VLID)
      }        
    log.debug (" getEXPEPRArticles => afte filter flatLb size :"+flatLb.size)
    /*prepare article and its store list */
    lbExpDistArt = ListBuffer().++=:(flatLb.groupBy(omArtFunc).map(ele => omArtWithStFunc(ele._1, ele._2)).toList)
    log.info(s"${RootAppConstants.TRANS_END}  getEXPEPRArticles ...Call=>"+ getLogDuration(startTime))
    lbExpDistArt
  } // end of  getDistArticles
  
  
  
  /*get the NEW and fresh distribution  articles */
  private  def getFreshArticles( con:Connection, projArtId:Int= -1): ListBuffer[OMSDArticleEntity] = {
    var newDistArts = new ListBuffer[OMSDArticleEntity]
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    try {
      if (filterEnty != None) {

        /* Get the In Memory Article Information */
        try {
          log.info("Start inmemory ...Call=>"); val startTime1 = getLogTime
          articleMD = RootApp.proxyMD.getArticleInfoMap(filterEnty.get.getDelDate)
          log.info("After inmemory ...Call=>"+ getLogDuration(startTime1))
        } catch {
          case e: Exception => {
            throw new Exception("  In memory data not loaded.Please contact Administrator...")
          }
        }

        /*get all the available articles for the fresh distribution*/
        val lbFreshDistArt    = getNewArts(false,0, con,projArtId)
        
        /*already distributed articles which are in NEW status  */
         newDistArts    = getEXPEPRArticles(projArtId)
        
        /* If an avg and ordNr cointiants in both list then consider only the article from disrtibuted list*/
        val existNewLi = newDistArts.map(ele => (ele.avg + "-" + ele.ordNo)).toList
        newDistArts.++=( lbFreshDistArt.filter(ele => !(existNewLi.contains(ele.avg + "-" + ele.ordNo)))) 

        
        /*filter the article based on the stock order assortment */
        if (newDistArts.size > 0) newDistArts=filterArticles(newDistArts, articleMD)
                
        /*set the additional  article information */
        log.info("Start setArticleInfo ...Call=>"); val startTime10 = getLogTime
        if (newDistArts.size > 0) setArticleInfo(newDistArts, articleMD, con)
        log.info("After setArticleInfo ...Call=>"+getLogDuration(startTime10))

        /*apply filter for sgNr,artDesc,subSysNr */        
        if (newDistArts.size > 0) newDistArts = applyArtFilter(newDistArts)        
   
        /*set the additional  article information */
        if (newDistArts.size > 0) buildArtDcStRelation(newDistArts)

        /*set the moq and factor for the article and DC combination		 	 */
        log.info("Start setSuppMOQAndFactor ...Call=>"); val startTime6 = getLogTime
        if (newDistArts.size > 0) setSuppMOQAndFactor(newDistArts, con)
        log.info("After setSuppMOQAndFactor ...Call=>"+getLogDuration(startTime6))
		
		/*set packing type information details*/
        log.info("Start setpackingType ...Call=>"); val startTime7 = getLogTime
        if (newDistArts.size > 0) setVAInfo(newDistArts, con)
        log.info("After setpackingType ...Call=>"+getLogDuration(startTime7))
		
        /*set the available qty at article and dc level 	 */
        log.info("Start setAvailQty ...Call=>"); val startTime8 = getLogTime
        if (newDistArts.size > 0) setAvailQty(newDistArts, con)
        log.info("After setAvailQty ...Call=>"+getLogDuration(startTime8))

           
	 	/*
	 	 * set split information at store level and article level 
	 	 */
	 	/*log.debug("Start setIsSplitAllowedAndMaxSplitInfo ...Call=>")

	 	if (newDistArts.size > 0 ) setIsSplitAllowedAndMaxSplitInfo(newDistArts,con )
	 	log.debug("End setIsSplitAllowedAndMaxSplitInfo ...  Call=>")  */      
     log.info("Start setStoreShareValue ...Call=>"); val startTime12 = getLogTime
     if(newDistArts.size > 0 && filterEnty.isDefined && filterEnty.get.getDistributionKey && filterEnty.get.isNewDist)
      setStoreShareValue(newDistArts, filterEnty.get.puar)
      log.info("After setStoreShareValue ...Call=>"+getLogDuration(startTime12)) 
        
	 	/* set store  stock information 
	 	log.debug("Start setOpenStoreStock ...Call=>")
	 	if (newDistArts.size > 0 ) setOpenStoreStock( newDistArts,con )
	 	log.debug("End setOpenStoreStock ...  Call=>")        
       */ 
      } // end of  filterEnty != None
    } catch {
      case e: Exception => {
        log.error(" getFreshArticles() operation is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
    } //end of try	  
    newDistArts
  } // end of getFreshArticles  


  /*get all the articles which are available for new distribution*/
  private def getNewArts(isUseOrdNr:Boolean= false ,ordNo:Long, con: Connection, projArtId:Long = -1): ListBuffer[OMSDArticleEntity] = {
    log.info(s"${RootAppConstants.TRANS_BEGIN}  getNewArts ...Call=>"); val startTime = getLogTime
    var lbExpDistArt = new ListBuffer[OMSDArticleEntity]
    var prst: PreparedStatement = null
    var query4New = ""
    try {
      
       if(projArtId > 0) query4New = qry4FreshDistArticles + qry4FreshDistArticlesWhereClause + filterEnty.get.getOMSDFreshDistWhereClause() + " and zlb.projektartikel_xd_id= " +projArtId
       else if(isUseOrdNr) query4New = qry4FreshDistArticles + qry4FreshDistArticlesWhereClause + filterEnty.get.getOMSDFreshDistWhereClause() + " and zlb.bestell_nr= " +ordNo
      else query4New = qry4FreshDistArticles+ qry4FreshDistArticlesWhereClause + filterEnty.get.getOMSDFreshDistWhereClause()
      

      
      
      log.debug(" getNewArts()=>query4New:" + query4New)
      prst = con.prepareStatement(query4New.toString())
      val rs = prst.executeQuery()
      while (rs.next()) {
        val artNo = rs.getInt("artNo")
        val varNo = rs.getInt("varNo")
        val gebiNo = rs.getInt("gebiNo")
        val subSysNo = rs.getInt("subSysNo")
        val ufmPrice = rs.getFloat("ufmPrice")
        val ordNo = rs.getLong("ordNo")
        val stocOrdDay = rs.getDate("stocOrdDay")
        val stocDelDay = rs.getDate("stocDelDay")
        val suppNo = rs.getInt("suppNo")
        val suppName = rs.getString("suppName")
        val ordQty = rs.getFloat("ordQty")
        
        var phyQty = Option(rs.getFloat("phyQty"))
        if (rs.wasNull) phyQty = None

        val distQty = rs.getFloat("distQty")
        val projArtId = rs.getInt("projArtId")
        val tid = rs.getLong("tid")
        val projId = rs.getLong("projectId")
        val dbprojVLId = rs.getLong("projectVLId")
        val bol= if(rs.getInt("IBC_KZ")==1)true else false
        val entity = OMSDArticleEntity(0, artNo, varNo, gebiNo, ufmPrice, ordNo, 1, false, "",
          stocOrdDay, stocDelDay, filterEnty.get.delDayFrom,filterEnty.get.ordDay, suppNo,suppName,  phyQty, ordQty, distQty, projArtId,tid,-1)

       // entity.tid_=(tid)
          entity.setIBCheck_=(bol)
        entity.subSysNo_=(subSysNo)
        entity.projId_=(projId)
        entity.projVLId_=(dbprojVLId)
        
        lbExpDistArt.append(entity)
      } // end of while loop
      
       /* QC20275:Performance Imp   */
      val lbPuarVLIds = eksgProjVLIds.filter(_._1 == filterEnty.get.puar).map(_._2)
      log.debug("getNewArts()=>  lbPuarVLIds size:"+lbPuarVLIds.size)
      lbExpDistArt = lbExpDistArt.filter(ele => lbPuarVLIds.contains(ele.projVLId))
      
      if (filterEnty.get.getAssortmentID  != 0l) {
         val VLID = RootApp.glue.executeQuery(qry4projVLID,List(filterEnty.get.getAssortmentID)).getOrElse("-1").toString().toLong
         lbExpDistArt = lbExpDistArt.filter(_.projVLId==VLID)
      }      
       
      if (rs != null) rs.close()
    } catch {
      case e: Exception => {
        log.error(" getNewArts() operation is failed:" ,e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
      log.info(s"${RootAppConstants.TRANS_END}  getNewArts ...Call=>"+ getLogDuration(startTime))
    } //end of try	  
    lbExpDistArt
  } // getNewArts
  
  /*get all the articles which are available for new distribution*/
  private def getAddedArts(tidProjArtIds:String, con: Connection): ListBuffer[OMSDArticleEntity] = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMSD getAddedArts process started.")
    var lbExpDistArt = new ListBuffer[OMSDArticleEntity]
    var prst: PreparedStatement = null
    try {
      val inClause = " and zlb.tid||':'|| zlb.projektartikel_xd_id in (" + tidProjArtIds + ") " 
      val query4New = qry4AddedArticles +  inClause + filterEnty.get.getOMSDFreshDistWhereClause(true)
      log.debug(" tidProjArtIds:" + tidProjArtIds)
      log.debug(" getAddedArts()=>query4New:" + query4New)
      prst = con.prepareStatement(query4New.toString())
      //prst.setString(1, tidProjArtIds)
      val rs = prst.executeQuery()
      while (rs.next()) {
        val artNo = rs.getInt("artNo")
        val varNo = rs.getInt("varNo")
        val gebiNo = rs.getInt("gebiNo")
        val subSysNo = rs.getInt("subSysNo")
        val ufmPrice = rs.getFloat("ufmPrice")
        val ordNo = rs.getLong("ordNo")
        val stocOrdDay = rs.getDate("stocOrdDay")
        val stocDelDay = rs.getDate("stocDelDay")
        val suppNo = rs.getInt("suppNo")
        val suppName = rs.getString("suppName")
        val ordQty = rs.getFloat("ordQty")
        
        var phyQty = Option(rs.getFloat("phyQty"))
        if (rs.wasNull) phyQty = None

        val distQty = rs.getFloat("distQty")
        val projArtId = rs.getInt("projArtId")
        val tid = rs.getLong("tid")
        val projId = rs.getLong("projectId")
        val dbprojVLId = rs.getLong("projectVLId")

        val entity = OMSDArticleEntity(0, artNo, varNo, gebiNo, ufmPrice, ordNo, 1, false, "",
          stocOrdDay, stocDelDay, filterEnty.get.delDayFrom,filterEnty.get.ordDay, suppNo,suppName,
          phyQty, ordQty, 0, projArtId,tid,-1)

        entity.subSysNo_=(subSysNo)
        entity.projId_=(projId)
        entity.is1StAddArtcile_=(true)
         entity.projVLId_=(dbprojVLId)
        
        
        lbExpDistArt.append(entity)
      } // end of while loop
      
       /* QC20275:Performance Imp   */
      val lbPuarVLIds = eksgProjVLIds.filter(_._1 == filterEnty.get.puar).map(_._2)
      log.debug("getAddedArts()=>  lbPuarVLIds size:"+lbPuarVLIds.size)
      lbExpDistArt = lbExpDistArt.filter(ele => lbPuarVLIds.contains(ele.projVLId))
      
      if (filterEnty.get.getAssortmentID  != 0l) {
         val VLID = RootApp.glue.executeQuery(qry4projVLID,List(filterEnty.get.getAssortmentID)).getOrElse("-1").toString().toLong
         lbExpDistArt = lbExpDistArt.filter(_.projVLId==VLID)
      }   
      
      if (rs != null) rs.close()

    } catch {
      case e: Exception => {
        log.error(" getNewArts() operation is failed:" ,e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
	  log.info(s"${RootAppConstants.TRANS_END} OMSD getAddedArts process ended.")

    } //end of try	  
    lbExpDistArt
  } // getNewArts

  /*get the article based on the given tid ,tid_lief and projArtId for refresh the article in store panel*/
  def getExistsArticle(artEnty: OMSDArticleEntity,fetchFromNew:Boolean= false, isOrdArtReq:Boolean = false): ListBuffer[OMSDArticleEntity] = {
    val con = RootApp.datasource.getConnection()
    var lbExpDistArt = new ListBuffer[OMSDArticleEntity]
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    var qry4Execution ="" 
    try {
      con.setAutoCommit(false)
      if (filterEnty != None) {
        /* Get the In Memory Article Information */
        try {
          articleMD = RootApp.proxyMD.getArticleInfoMap(filterEnty.get.getDelDate)
        } catch {
          case e: Exception => {
            throw new Exception("  In memory data not loaded.Please contact Administrator...")
          }
        }

        /*in case of  save from store screen first time distribution doesn't contain ExpNr in article entity  then read expNr from save article from the DB*/
        val expNr = () => artEnty.expNr <= 0 match {
          case true => {
            /*In case of addArticle and fresh distribution always return 1 */
            if ( artEnty.is1StAddArtcile  ||artEnty.isAddedArticle ) 1
            else sdCUDGlue.getExpNr(artEnty, filterEnty, (filterEnty.get.isNewDist), con)
          }
          case _ => artEnty.expNr
        }

        if (artEnty.isFreshDist && fetchFromNew) {
          val proArtId = if(isOrdArtReq)artEnty.projArtId else -1
          lbExpDistArt= getNewArts(true,artEnty.ordNo,con,proArtId)
          //qry4Execution = qry4FreshDistArticles + filterEnty.get.getOMSDFreshDistWhereClause()
          //log.debug(" getExistsArticle()=> qry4Execution for fresh distribution:" + qry4Execution)

        } else {
          val whereClause = if(isOrdArtReq) " and dist.BESTELL_DAT = \'" + DateUtil.getQueryDate(artEnty.distOrdDay) + "\'" + " and zbv.projektartikel_xd_id = " + artEnty.projArtId
         else " and dist.BESTELL_DAT = \'" + DateUtil.getQueryDate(artEnty.distOrdDay) + "\'" + " and zbv.tid_lief = " + artEnty.tid + " and zbv.projektartikel_xd_id = " + artEnty.projArtId + " and export_nummer = " + expNr()
          qry4Execution = qry4DistArticles + filterEnty.get.getOMSDEXPDistWhereClause(false) + whereClause
          log.debug(" getExistsArticle() qry4Execution:=>" + qry4Execution)
          /*get all the flat order entities */
          var flatLb = _load(qry4Execution, Nil)
          
           log.debug (" getExistsArticle => before filter flatLb size :"+flatLb.size)  
		  /* QC20275:Performance Imp   */
		      val lbPuarVLIds = eksgProjVLIds.filter(_._1 == filterEnty.get.puar).map(_._2)
		      log.debug("getExistsArticle()=>  lbPuarVLIds size:"+lbPuarVLIds.size)
		      flatLb = flatLb.filter(ele => lbPuarVLIds.contains(ele.projVLId))
		      
		      if (filterEnty.get.getAssortmentID  != 0l) {
		         val VLID = RootApp.glue.executeQuery(qry4projVLID,List(filterEnty.get.getAssortmentID)).getOrElse("-1").toString().toLong
		         flatLb = flatLb.filter(_.projVLId==VLID)
		      }        
		    log.debug (" getExistsArticle() => afte filter flatLb size :"+flatLb.size)          
          
		    
		    
        /*prepare article and its store list */
	      lbExpDistArt = ListBuffer().++=:(flatLb.groupBy(omArtFunc).map(ele => omArtWithStFunc(ele._1, ele._2)).toList)

        }
        

        /*filter the article based on the stock order assortment */
        if (lbExpDistArt.size > 0) lbExpDistArt=filterArticles(lbExpDistArt, articleMD)
        
        
        /*set the additional  article information */
        if (lbExpDistArt.size > 0) setArticleInfo(lbExpDistArt, articleMD, con)

        /*apply filter for sgNr,artDesc,subSysNr */
        if (lbExpDistArt.size > 0) lbExpDistArt = applyArtFilter(lbExpDistArt)

        /*set the additional  article information */
         if (lbExpDistArt.size > 0) buildArtDcStRelation(lbExpDistArt)
         
         
        /*set the mms price 	 */
        log.debug("Start setAvailQty ...Call=>")
        if (lbExpDistArt.size > 0) setAvailQty(lbExpDistArt, con)
        log.debug("After setAvailQty ...Call=>")         

        /*set the moq and factor for the article and DC combination		 	 */
        log.debug("Start setSuppMOQAndFactor ...Call=>")
        if (lbExpDistArt.size > 0) setSuppMOQAndFactor(lbExpDistArt, con)
        log.debug("After setSuppMOQAndFactor ...Call=>")        
        
		/*set packing type information details*/
         log.debug("Start setpackingType ...Call=>")
        if (lbExpDistArt.size > 0) setVAInfo(lbExpDistArt, con)
        log.debug("After setpackingType ...Call=>")
        
       /*   QC20275:Performance Improvement    */  
        /* set information at store level */
        (lbExpDistArt.headOption) match {
          case Some(art) => art.stores.foreach(st => st.setRequiredValues(artEnty.stores.filter(_.hier_lfd == st.hier_lfd)))
          case _ => /* Nothing to do*/ 
        }  
        
         if(lbExpDistArt.size > 0 && filterEnty.isDefined && filterEnty.get.getDistributionKey && filterEnty.get.isNewDist)
         setStoreShareValue(lbExpDistArt, filterEnty.get.puar)
               
/*
        /*
	 	 * set split information at store level and article level 
	 	 */
        log.debug("Start setIsSplitAllowedAndMaxSplitInfo ...Call=>")
        if (lbExpDistArt.size > 0) setIsSplitAllowedAndMaxSplitInfo(lbExpDistArt, con)
        log.debug("End setIsSplitAllowedAndMaxSplitInfo ...  Call=>")

        /* set store  stock information */
        log.debug("Start setOpenStoreStock ...Call=>")
        if (lbExpDistArt.size > 0) setOpenStoreStock(lbExpDistArt, con)
        log.debug("End setOpenStoreStock ...  Call=>")

*/        

        ArticleAdditionalInfoUtil.setOMArtAddlInfo(lbExpDistArt,con)
        
        debugInfo(lbExpDistArt)

        /* Commit the total transaction */
        con.commit()
        log.info("End getExistsArticle()")

      } // end of  filterEnty != None
    } catch {
      case e: Exception => {
        log.error("getExistsArticle() operation is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try	  
    lbExpDistArt
  } // end of getExistsArticle  

  /*  preparing the store list from artilce ,DC and store relation and assigning to article*/
  def buildArtDcStRelation(artLi: ListBuffer[OMSDArticleEntity]): Unit = {
    log.info(s"${RootAppConstants.TRANS_BEGIN}  buildArtDcStRelation ...Call=>"); val startTime = getLogTime
    /*  get store info  */
    log.info("Start buildArtDcStRelation ...store inmemory Call=>"); val startTime1 = getLogTime
    val storeMD = RootApp.proxyMD.getStoreInfoMap()
    log.info("After buildArtDcStRelation ...store inmemory Call=>"+getLogDuration(startTime1))
    log.info("inside buildArtDcStRelation size of artLi ...=>" +artLi.size)
    
    def getBcCodeValue(filterEnty:OMFilterEntity,ele: ArtDCStoreTreeEntity):Boolean={
    
    if(filterEnty.prmBC!=""){
      ele.bkCode==filterEnty.prmBC.toInt
    }
    else{
      ele.bkCode<=2
    }    
   } 

    /* Get the art, dc, st info from in memory data */
    log.info("Start buildArtDcStRelation ...inmemory Call=>"); val startTime2 = getLogTime
    var artDcStInfoMap =   RootApp.proxyMD.getArtDCStoreInfoMap(filterEnty.get.delDayFrom)
    log.info("After buildArtDcStRelation ...inmemory Call=>"+getLogDuration(startTime2))
    
    var mdResult = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && getBcCodeValue(filterEnty.get,ele)))


    artLi.foreach(artEle => {

    var lbSt = new ListBuffer[OMSDStoreEntity]
      
      if( !filterEnty.get.isNewDist  )  {
           artDcStInfoMap =  RootApp.proxyMD.getArtDCStoreInfoMap(artEle.distDelDay,null,false)
           mdResult = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2 ))
      }
    
      /*get the list of article/dc/store relation for the each matching distributed article */
      val liSt4ArtDc = if( !filterEnty.get.isNewDist && artEle.artStatus.equalsIgnoreCase(RootAppConstants.STATUS_CLO) ) mdResult.filter(ele => ele.avg == artEle.avg && ele.dcId == filterEnty.get.dcNo.toInt )
                       else mdResult.filter(ele => ele.avg == artEle.avg && ele.dcId == filterEnty.get.dcNo.toInt && ele.projId == artEle.projId)
      
      /*loop each store from im-memory and attach to the main article list*/
      liSt4ArtDc.foreach(mdStEle => {
         /*setting store name and store id */
          var stName = ""
          var stNr = 0
          var bc =0
          storeMD.contains(mdStEle.hierLfd) match {
            case true => {
              stName = storeMD.get(mdStEle.hierLfd).get.stName
              stNr = storeMD.get(mdStEle.hierLfd).get.stNr
              bc = mdStEle.bkCode            
            }
            case false => {
              log.info("The store hierlfd "+mdStEle.hierLfd+" related record is not available in the StoreMD ")
              val storeInfo = getStoreIDByHierlfd(mdStEle.hierLfd)
              if (storeInfo._1 != 0) { stNr = storeInfo._1; stName = storeInfo._2 }

            }
          }
        
        if (filterEnty.get.selStIdLi.contains(stNr.toString())) { // respect the filter  store selection 
          /*prepare from the  in memory data */
          val storeEnty = OMSDStoreEntity(stNr, stName, bc,0l, true, 0f, 0f, 0f, 0f, 0f, 0l, "", mdStEle.hierLfd)
          storeEnty.blockingCode_=(mdStEle.bkCode)
          val lbMatchedSt = artEle.stores.filter(_.hier_lfd == mdStEle.hierLfd)
          if (!lbMatchedSt.isEmpty) {
            val stEle = lbMatchedSt.head
            storeEnty.distQty1_=(stEle.distQty1); storeEnty.distQty2_=(stEle.distQty2)
            storeEnty.distQty3_=(stEle.distQty3); storeEnty.distQty4_=(stEle.distQty4)
            storeEnty.tid_=(stEle.tid); storeEnty.tid_lief_=(stEle.tid_lief)
            storeEnty.orgDistQty_=(stEle.orgDistQty); storeEnty.salesOrdNo_=(stEle.salesOrdNo)
            storeEnty.distUpdStatus_=(stEle.distUpdStatus)
            storeEnty.orderNo_=(stEle.orderNo)
          }
          if(lbSt.filter(_.hier_lfd == mdStEle.hierLfd).isEmpty)lbSt.append(storeEnty)
          
        } // end of contains check 
      }) // end of liSt4ArtDc.foreach
      
      //display only stores with quantities for SSSO
      if(filterEnty.get.disOrdTyp.equals(RootAppConstants.STOC_DIST_TYP_UI) &&
          filterEnty.get.orderView.equals(RootAppConstants.SELF_SERVICE_STOCK_ORDER_UI)) {
    	  lbSt = lbSt.filter((store: OMSDStoreEntity) => {
    	    artEle.stores.exists((artElementStore: OMSDStoreEntity) =>  {
    	      artElementStore.hier_lfd == store.hier_lfd})
    	  })
      }

      /*if no store exist for an article remove the article from article list */
      if (lbSt.isEmpty) artLi.-=(artEle)
      else {
        val divQty = artEle.stores.filterNot(ele => lbSt.map(_.hier_lfd).contains(ele.hier_lfd)).foldLeft(0f)(_+_.orgDistQty)
        log.debug( " divQty:"+divQty)
        artEle.stores.clear();
        artEle.stores.appendAll(lbSt.sortBy(ele => ele.sid))
        artEle.stores.foreach(_.divQty_=(divQty))
        /* set blocking code at article level for dispaly purpose */
        artEle.artBlockingCode= if ( artEle.stores.filter(_.blockingCode <2  ).isEmpty ) "2"  else null
      }
    })
  log.info(s"${RootAppConstants.TRANS_END}  buildArtDcStRelation ...Call=>" +getLogDuration(startTime))
  } // end of buildArtDcStRelation 
  
  def filterArticles(artLb: ListBuffer[OMSDArticleEntity], 
      artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]): ListBuffer[OMSDArticleEntity] = {
    artLb.filter(isArtExists(_, artMD))
  } // end of  filterArticles
  

  
  def isArtExists(art: OMSDArticleEntity, artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]):Boolean ={
    !(artMD.values.filter(ele => art.avg == ele.avg && art.projId == ele.projId).isEmpty)
  }// end of isArtExists
  
  /**
   * set the article information like article desc , sg nr, cbbnr etc..from "In Memory Data"
   */
  def setArticleInfo(artLi: ListBuffer[OMSDArticleEntity], artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    artLi.foreach(artEle => {
      if (artMD.contains(artEle.avg)) { 
        artEle.artDesc = (artMD.get(artEle.avg).get.articleDescription)
        artEle.subSysNo_=((artMD.get(artEle.avg).get.subSysNr))
        artEle.sgNr_=((artMD.get(artEle.avg).get.sgNr))
        artEle.cbb_=((artMD.get(artEle.avg).get.cntBundle))
        artEle.merchGrp_=((artMD.get(artEle.avg).get.merchandiseGroup))
        artEle.kgPiece_=((artMD.get(artEle.avg).get.kgpiece))
        /*if projId not exists in stoc order then assign from "IN MEMORY " */
        ( artEle.projId > 0l ) match {
          case false => artEle.projId_=(artMD.get(artEle.avg).get.projId)
          case _ => /*nothing to do */
        }
        artEle.sortText_=(artMD.get(artEle.avg).get.sortText)
        artEle.sizeText_=(artMD.get(artEle.avg).get.sizeText)
        
      } else {
        try {
          prst = con.prepareStatement(artInfoQry.toString())

          prst.setInt(1, RootApp.vl_HierLfd)
          prst.setInt(2, artEle.art)
          prst.setInt(3, artEle.variant)
          prst.setInt(4, artEle.gebi)
          prst.setDate(5, DateUtil.toSqlDate(filterEnty.get.getDelDate))
          prst.setDate(6, DateUtil.toSqlDate(filterEnty.get.getDelDate))
          prst.setDate(7, DateUtil.toSqlDate(filterEnty.get.getDelDate))
          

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
          prst.setDate(4, DateUtil.toSqlDate(filterEnty.get.getDelDate))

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

  /**
   * Preparation of filtered artikels
   */
  def applyArtFilter(lbArtEnt: ListBuffer[OMSDArticleEntity]): ListBuffer[OMSDArticleEntity] = {
    var lbArt = new ListBuffer[OMSDArticleEntity]
    
    lbArt ++= lbArtEnt
    /* Filtered artikels based on the  sgNo  */
    if (filterEnty.get.sgNr != null && !filterEnty.get.sgNr.equals("")) {
      lbArt = applySgNrFilter(UFMUtils.doSplit(filterEnty.get.sgNr), lbArt) // pass hmResult as parameter
    }

    /*Filtered artikels based on the  subSysNr  */
    if (filterEnty.get.subSysNr != null && !filterEnty.get.subSysNr.equals("")) {
      lbArt = applySubSysNrFilter(UFMUtils.doSplit(filterEnty.get.subSysNr), lbArt) // pass hmResult as parameter
    }

    /*Filtered artikels based on the  artDesc*/
    if (filterEnty.get.artDesc != null && !filterEnty.get.artDesc.equals("")) {
      lbArt = applyArtDescFilter(filterEnty.get.artDesc, lbArt) // pass hmResult as parameter
    }
    if (filterEnty.get.merGroupId != null && !filterEnty.get.merGroupId.equals("")) {
      lbArt = getArtBsdOnMerchandiseGroupSearch(filterEnty.get.merGroupId, lbArt) // pass hmResult as parameter
    }

    lbArt

  } //end of applyArtFilter

  /**
   * Get the valid articles based on artikel description, search
   */
  def applyArtDescFilter(artDesc: String, lbArtEnty: ListBuffer[OMSDArticleEntity]): ListBuffer[OMSDArticleEntity] = {
    var lbArt = new ListBuffer[OMSDArticleEntity]
    /* Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /* Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        lbArtEnty.foreach(ele => if (ele.artDesc.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
          lbArt.append(ele)
        }) // end of art loop 		      

      } else if (artDesc.trim().startsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")

        lbArtEnty.foreach(ele => if (ele.artDesc.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          lbArt.append(ele)
        })

      } else if (artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")

        lbArtEnty.foreach(ele => if (ele.artDesc.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          lbArt.append(ele)
        })

      } else {
        var descCriteria = artDesc

        lbArtEnty.foreach(ele => if (ele.artDesc.trim.equalsIgnoreCase(descCriteria.trim())) {
          lbArt.append(ele)
        })
      } // end of else 
    } // end of "artDesc" null check
    lbArt
  } //end of applyArtDescFilter	    

  def getArtBsdOnMerchandiseGroupSearch(merGroupId: String, artMD: ListBuffer[OMSDArticleEntity]): ListBuffer[OMSDArticleEntity] ={
     var lbArt = new ListBuffer[OMSDArticleEntity]
    log.debug(" merGroupId:"+merGroupId )
  //  var mk=merGroupId.substring(0, 4)
    
    /* Apply article description filter, on master list */
        if (merGroupId !=null && merGroupId.trim() != "") {
         
          if (merGroupId.trim().endsWith("/")) {            
             artMD.foreach(ele => if (ele.merchGrp.trim().toLowerCase.startsWith(merGroupId.trim().toLowerCase)) {
          lbArt.append(ele)
         })               
         
          } else {
         //   var criteria = merGroupId
            artMD.foreach(ele => if (ele.merchGrp.trim.equalsIgnoreCase(merGroupId.trim())) {
          lbArt.append(ele)
            })
          }
            // end of else 
        }// end of "artDesc" null check
    

    lbArt
  }//end of getArtBsdOnArtDescSearch      
  
  /**
   * Get the valid articles based on sgNo search
   */
  def applySgNrFilter(sgNr: String, liArt: ListBuffer[OMSDArticleEntity]): ListBuffer[OMSDArticleEntity] = {
    var lbArt = new ListBuffer[OMSDArticleEntity]
    if (sgNr != null && sgNr.trim() != "") {
      val arrSg: Array[String] = if (sgNr.contains(',')) sgNr.split(',')
      else Array("")
      if (sgNr.contains(',')) {
        for (x <- arrSg) {
          if (checkIfNumber(x)) {
            val lbSgNr = liArt.filter(_.sgNr == x.toInt)
            lbArt.appendAll(lbSgNr)

          } // end of number check 
        }
      } else {
        if (checkIfNumber(sgNr)) {

          val lbSgNr = liArt.filter(_.sgNr == sgNr.toInt)
          lbArt.appendAll(lbSgNr)
        }
      }
    }
    //log.debug("filtered list size:  "+hmResult.size)
    lbArt

  } //end of applySgNrFilter		    

  /**
   * Get the valid articles based on subSysNr search
   */
  def applySubSysNrFilter(subSysNr: String, lbArtEnty: ListBuffer[OMSDArticleEntity]): ListBuffer[OMSDArticleEntity] = {
    var lbArt = new ListBuffer[OMSDArticleEntity]
    if (subSysNr != null && subSysNr.trim() != "") {
      val arrSg: Array[String] = if (subSysNr.contains(',')) subSysNr.split(',')
      else Array("")
      if (subSysNr.contains(',')) {
        for (x <- arrSg) {
          if (checkIfNumber(x)) {
            val lbSubSys = lbArtEnty.filter(_.subSysNo == x.toInt)
            lbArt.appendAll(lbSubSys)
          } // end of number check 
        } // end of for loop
      } else {
        if (checkIfNumber(subSysNr)) {
          val lbSubSys = lbArtEnty.filter(_.subSysNo == subSysNr.toInt)
          lbArt.appendAll(lbSubSys)
        }
      }
    }
    lbArt
  } //end of applySubSysNrFilter	  

  /**
   * checking the number validity
   */
  def checkIfNumber(str: String): Boolean = {
    var result = true
    try {
      Integer.parseInt(str)
    } catch {
      case ex: NumberFormatException => result = false
      case _: NumberFormatException => result = false
    }
    result
  } // end of checkIfNumber

  def getLogTime():Date = Calendar.getInstance().getTime()
  
  def getLogDuration(stDt:java.util.Date):String = {
    var result = " Duration - hh:mm:ss = 0:0:0"  
    val millis = Math.abs(Calendar.getInstance().getTime().getTime() - stDt.getTime());
    result = "  Duration - hh:mm:ss = 0:" +   (TimeUnit.MILLISECONDS.toMinutes(millis)) + ":" + (millis / 1000) % 60 
    result
  }
 

  /* Update MOQ and FACTOR for the DC and article */
  def setSuppMOQAndFactor(lbArtEnt: ListBuffer[OMSDArticleEntity], con: Connection): Unit = {
    var stmt: CallableStatement = con.prepareCall("{call zb020k01.GET_MIAB_MENGE_VIELFACH(?,?,?,?,?,?,?,?)}")
    try {

      lbArtEnt.foreach(eleArt => {
        /*Getting  moq and factor for  the DC and article*/
        val liMoqOrdFact = getMOQAndFactor(eleArt.art, eleArt.variant, eleArt.gebi, filterEnty.get.dcNo.toInt, stmt, con)
        var moq = 1f; var orderFactor = false;
        if (liMoqOrdFact.size >= 2) { moq = liMoqOrdFact(0); orderFactor = (if (liMoqOrdFact(1) == 0f) false else true) }
        eleArt.moq_=(moq)
        eleArt.ordFactor_=(orderFactor)
      }) // end of article
    } catch {
      case sqlE: SQLException => {
        log.error(" setSuppMOQAndFactor() failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("setSuppMOQAndFactor() failed:" ,e)
        //throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
  } // end of setSuppMOQAndFactor

  /*
   * set  va  Info
   */
  def setVAInfo(lbArtEnt: ListBuffer[OMSDArticleEntity], con: Connection) = {

    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(vaQry.toString())
      log.debug(" vaQry.toString():" + vaQry.toString())

      lbArtEnt.foreach(eleArt => {
        val packingType = getVA(eleArt.art, eleArt.gebi, con, pStmt)
        eleArt.packingType_=(packingType) // set the VA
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
   * To get  packing type information
   */
  def getVA(artNr: Int, gebiNr: Int, con: Connection, pStmt: PreparedStatement): String = {
    var packingType = ""
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setDate(1, DateUtil.getCurrentDate())
      pStmt.setInt(2, artNr)
      pStmt.setInt(3, gebiNr)

      rs = pStmt.executeQuery()
      while (rs.next()) {
        packingType = rs.getString("va")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getVA() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    packingType
  } //end of getVA    

  /**To get the moq and  factor   for that DC and article */
  def getMOQAndFactor(artNo: Int, varNo: Int, bundleNo: Int, dcNo: Int, stmt: CallableStatement, con: Connection): ListBuffer[Float] = {
    var liResult = new ListBuffer[Float]()
    try {
      /* set the input values */
      stmt.setInt(1, artNo)
      stmt.setInt(2, varNo)
      stmt.setInt(3, bundleNo)
      stmt.setInt(4, RootApp.vl_HierLfd)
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
      case e: Exception => log.error(" getMOQAndFactor() failed " ,e)
    }

    liResult
  }//end of getMOQAndFactor 
  
  
  /**
   * To set MMS BUBP price
   */
  def setBUBP(artLi: ListBuffer[OMSDArticleEntity], con: Connection): Unit = {

    var prstZTAIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")

    val prstBUBPIns = con.prepareStatement(tempCalcBUBPQuery.toString())
    log.debug(" prstBUBPIns:" + tempCalcBUBPQuery.toString())

    val defBUBPParamStmt = con.prepareStatement(defBUBPParamQuery.toString())
    log.debug(" defBUBPParamStmt:" + defBUBPParamQuery.toString())

    val pBUBPPriStmt = con.prepareStatement(bubpPriceQuery.toString())
    log.debug(" pBUBPPriStmt:" + bubpPriceQuery.toString())

    var defBUBParam = 0
    try {

      val uniqueArtLi = artLi.groupBy(ele => ele.avg)
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      uniqueArtLi.foreach(liEle => {
        prstZTAIns.setInt(1, liEle._2.head.art)
        prstZTAIns.setInt(2, liEle._2.head.variant)
        prstZTAIns.setInt(3, liEle._2.head.gebi)
        prstZTAIns.addBatch()
      })

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstZTAIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /*inserting 	data from ma_var_lief_dat to GTT table  "zb_temp_calc_bubp"*/
      prstBUBPIns.execute()

      /*Getting the default BUBP parameter*/
      val defRs = defBUBPParamStmt.executeQuery()

      while (defRs.next()) {
        defBUBParam = defRs.getInt("bubpDefParam")
      } //end of while

      log.debug("defBUBParam:" + defBUBParam)
      artLi.foreach(eleArt => {
        val defBUBPDate = if (defBUBParam == 1) eleArt.stocDelDay else eleArt.stocOrdDay
        /* Get the bubp price for the given article ,var,suppNr and date */
        val bewBubpPrice = getBUBPPrice(eleArt.art, eleArt.variant, eleArt.suppNo, eleArt.stocOrdDay, eleArt.stocDelDay, defBUBPDate, con, pBUBPPriStmt)
        eleArt.mmsBubp_=(bewBubpPrice)

      }) // end of article    	  

      if (defRs != null) defRs.close()

    } catch {
      case sqlE: SQLException => {
        log.error("setBUBP failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("setBUBP  failed:" ,e)
        //throw e
      }
    } finally {

      if (pBUBPPriStmt != null) pBUBPPriStmt.close()
      if (prstBUBPIns != null) prstBUBPIns.close()
      if (defBUBPParamStmt != null) defBUBPParamStmt.close()
      if (prstZTAIns != null) prstZTAIns.close()

    } //end of try

  } //end of setBUBP 

  /**
   * To get the bubp price value
   */
  def getBUBPPrice(artNr: Int, varNr: Int, suppNr: Int, ordDay: Date, delDay: Date, defBUBPDate: Date, con: Connection, pStmt: PreparedStatement): BigDecimal = {
    var bubp: BigDecimal = 0
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, varNr)
      pStmt.setInt(3, suppNr)
      pStmt.setDate(4, DateUtil.toSqlDate(delDay))
      pStmt.setDate(5, DateUtil.toSqlDate(delDay)) // if bubp param is 1 then consider delivery  date 
      pStmt.setDate(6, DateUtil.toSqlDate(ordDay)) // if bubp param is 2 then consider order  date
      pStmt.setDate(7, DateUtil.toSqlDate(defBUBPDate)) // if bubp param is null then select default BUBP param then decide ordDay OR DelDay		
      rs = pStmt.executeQuery()
      while (rs.next()) {
        bubp = rs.getBigDecimal("bubpPrice")
      } //end of while
    } catch {
      case e: Exception => log.error("" ,e)
    } finally {
      if (rs != null) rs.close()
    }
    bubp
  } //end of getBUBPPrice

  /*
    * set the available qty  at article and DC level 
    */
  def setAvailQty(artLi: ListBuffer[OMSDArticleEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
      
    try {
      val artLiDB = ListBuffer[(Int, Int, Int, Int, Long,Float)]()
      val distDelDayUntil = artLi.map(_.distDelDay).max
      val query = availQtyQry.toString() + availQtyWhereClause 
      log.debug("available qty query: " + query)
      prst = con.prepareStatement(query.toString())
      prst.setDate(1, DateUtil.toSqlDate(distDelDayUntil))
       val rs = prst.executeQuery()
      while (rs.next()) {
      artLiDB.+=((rs.getInt("artNr"),rs.getInt("varNr"),rs.getInt("gebiNr"),rs.getInt("dcNr"), rs.getLong("orderNr"),rs.getFloat("availQty")))
        } // end of while loop
      /*code for calculating the available qty
         with respect to artNr and orderNr(ufm-293)*/
      artLi.groupBy(ele => (ele.art, ele.variant, ele.gebi)).foreach(artMap => {
        val orderNrList = artMap._2.map(_.ordNo)
        val availableQty = artLiDB.filter(ele => (ele._1 == artMap._1._1 && ele._2 == artMap._1._2
          && ele._3 == artMap._1._3 && ele._4 == filterEnty.get.dcNo.toInt))
          .filter(ele => orderNrList.contains(ele._5)).foldLeft(0f)(_ + _._6)
        artMap._2.foreach { ele => ele.availQty = availableQty }
      })
      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error("setAvailQty()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("setAvailQty()  failed:" ,e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
    } //end of try

  } // end of 	setAvailQty  

  /* set  the open stock information */
  def setOpenStoreStock(artLi: ListBuffer[OMSDArticleEntity], con: Connection) = {
    var prst: PreparedStatement = null
    var prstZTAIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    try {
      val uniqueArtLi = artLi.groupBy(ele => ele.avg)
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      uniqueArtLi.foreach(liEle => {
        prstZTAIns.setInt(1, liEle._2.head.art)
        prstZTAIns.setInt(2, liEle._2.head.variant)
        prstZTAIns.setInt(3, liEle._2.head.gebi)
        prstZTAIns.addBatch()
      })

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstZTAIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      log.debug(" openStockQuery:" + openStockQuery)
      prst = con.prepareStatement(openStockQuery.toString())
      val rs = prst.executeQuery()
      while (rs.next()) {
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")
        val ekGebiNr = rs.getInt("ekGebiNr")
        val openStock = rs.getFloat("openStock")
        val storeHierLfd = rs.getFloat("storeHierLfd")

        /* Prepare the article id, which will be used as unique key */
        var artID = new ArtVarGeb(artNr, varNr, ekGebiNr)
        artLi.foreach(artEle => {
          artEle.stores.foreach(stEle => {
            if (artEle.avg == artID && stEle.hier_lfd == storeHierLfd) stEle.storeStock_=(openStock) // assign the open stock
          }) // end of store loop 

        }) // end of articel loop 
      } // end of while loop		      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("setOpenStoreStock() failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setOpenStoreStock() failed:" ,e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
      if (prstZTAIns != null) prstZTAIns.close()
    } //end of finally
  } // end of setOpenStoreStock      

 /* set  the open stock information at article level  */
  def setOpenStStock4Article(artEnty:AnyRef, isOrdLineOnly:Boolean ,ordNr:Option[String]= None,filterEnty: Option[OMFilterEntity] = None ):Unit = {
    var prst: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {

      log.debug(" openStockQuery4Article:" + openStockQuery4Article)
      prst = con.prepareStatement(openStockQuery4Article.toString())
      isOrdLineOnly match {
        case true => {
          prst.setInt(1, artEnty.asInstanceOf[OMSDArticleEntity].art)
          prst.setInt(2, artEnty.asInstanceOf[OMSDArticleEntity].variant)
          prst.setInt(3, artEnty.asInstanceOf[OMSDArticleEntity].gebi)
        }
        case false => {
          prst.setInt(1, artEnty.asInstanceOf[OMSDArticleOrderEntity].art)
          prst.setInt(2, artEnty.asInstanceOf[OMSDArticleOrderEntity].variant)
          prst.setInt(3, artEnty.asInstanceOf[OMSDArticleOrderEntity].gebi)
        }

      }

      val rs = prst.executeQuery()
      while (rs.next()) {
        val openStock = rs.getFloat("openStock")
        val storeHierLfd = rs.getFloat("storeHierLfd")
        if (isOrdLineOnly) {
          artEnty.asInstanceOf[OMSDArticleEntity].stores.foreach(stEle => {
            if (stEle.hier_lfd == storeHierLfd) stEle.storeStock_=(openStock) // assign the open stock
          })
        } else if(ordNr.isDefined && !ordNr.get.equals("0")){ 
          artEnty.asInstanceOf[OMSDArticleOrderEntity].orderList.filter { ele =>ele.ordNo.toString().equals(ordNr.get)}.head.stores.foreach(stEle => {
          if (stEle.hier_lfd == storeHierLfd) stEle.storeStock_=(openStock) // assign the open stock
        })
      } else artEnty.asInstanceOf[OMSDArticleOrderEntity].stores.foreach(stEle => {
          if (stEle.hier_lfd == storeHierLfd) stEle.storeStock_=(openStock) // assign the open stock
        })
      
      } // end of while loop		      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("setOpenStStock4Article() failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setOpenStStock4Article() failed:" ,e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
      if (con != null) con.close()
    } //end of finally
  } // end of setOpenStStock4Article         
  
  
  
  /*set  the split information at store level and maximum store level spits allowed*/
  def setIsSplitAllowedAndMaxSplitInfo(artLi: ListBuffer[OMSDArticleEntity], con: Connection) = {
    val pStmt = con.prepareStatement(isSplitAllowedQry.toString())
    val maxSplitPreStmt = con.prepareStatement(maxSplitAtArtLevelQry.toString())
    try {
      log.debug(" isSplitAllowedQry.toString():" + isSplitAllowedQry.toString())
      log.debug(" maxSplitAtArtLevelQry.toString():" + maxSplitAtArtLevelQry.toString())
      artLi.foreach(eleArt => {
        eleArt.stores.foreach(stEle => {
          val liSplit = getIsSplitAllowed(stEle.hier_lfd, con, pStmt)
          if (liSplit.size >= 1) {
            val isSplitAllowed = (if (liSplit(0) == 0) false else true)
            stEle.isSplitAllowed_=(isSplitAllowed)
            if (isSplitAllowed) {
              val maxSpiltAllowed = getMaxSplitAllowed(eleArt.art, eleArt.variant, con, maxSplitPreStmt)
              stEle.maxSplitAtArtLevel_=(maxSpiltAllowed)
            }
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
      if (pStmt != null) pStmt.close()
      if (maxSplitPreStmt != null) maxSplitPreStmt.close()
    } //end of finally
  } // end of setIsSplitAllowedAndMaxSplitInfo 

  /*To get    the split information at store level  */
  def getIsSplitAllowed(storeHierLfd: Int, con: Connection, pStmt: PreparedStatement): ListBuffer[Int] = {
    var liResult = new ListBuffer[Int]()
    var rs: java.sql.ResultSet = null
    var kz_liefersplit = 0
    try {
      pStmt.setInt(1, storeHierLfd)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        kz_liefersplit = rs.getInt("kz_liefersplit")
        liResult.append(kz_liefersplit)

      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getisSplitAllowed() falied " ,e)
        throw e
    } finally {
      if (rs != null) rs.close()
    }
    //liResult.append(1) --For testing
    liResult
  } //end of getisSplitAllowed  

  /*get the maximu split aat article level*/
  def getMaxSplitAllowed(artNr: Int, varNr: Int, con: Connection, pStmt: PreparedStatement): Int = {
    var maxSplit = 0
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, varNr)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        maxSplit = rs.getInt("maxSplit")
        if (rs.wasNull()) maxSplit = 0
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getMaxSplitAllowed() falied " ,e)
        throw e
    } finally {
      if (rs != null) rs.close()
    }
    //maxSplit = 2 --For testing
    maxSplit
  }//end of getisSplitAllowed	
  
  /*To do the data sync operation of a given list of articles */
  def doSync(artLb: ListBuffer[OMSDArticleEntity], isExpReq: Boolean = false): Int = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMSD doSync process started.")
    var retResult = 0
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false)
      if (filterEnty != None) {
        /** Load Puar id  */
        filterEnty.get.puarId_=(new OMUtilGlue().getEksgId(filterEnty.get.puar))
        
        filterEnty.get.isNewDist match {
          case true => {
		  log.info("OMSD NEWDIST: Order day " + filterEnty.get.ordDay + " Del Day from: " + filterEnty.get.delDayFrom + " Del Day To: "+filterEnty.get.delDayUntil)
            /*Delete operation */
            val delLi = artLb.filter(ele => ele.getChangeType == StateChangeType.DELETE)
            delLi.foreach(delArt => { sdCUDGlue.doPysDelete(delArt, filterEnty, con) })

            /*Fresh Dist Insert operation */
            val addLi = artLb.filter(ele => ele.getChangeType == StateChangeType.ADD)
            addLi.foreach(addArt => { sdCUDGlue.doSaveFreshDist(addArt, filterEnty,isExpReq, false, false, con) })

            /*Fresh Dist Update operation */
            val updLi = artLb.filter(ele => ele.getChangeType == StateChangeType.UPDATE)
            updLi.foreach(updArt => { sdCUDGlue.doUpdFreshDist(updArt, filterEnty,isExpReq, con) })

            if (isExpReq) {
              artLb.foreach(artEle => { sdCUDGlue.doSetEPR4Export(artEle, filterEnty, con) })
              sdCUDGlue.doIns2Steuerung(filterEnty, con)
            } // end of isExpReq
          }
          
          case _ => {
		  log.info("OMSD: Order day " + filterEnty.get.ordDay + " Del Day from: " + filterEnty.get.delDayFrom + " Del Day To: "+filterEnty.get.delDayUntil)
            /*Delete operation */
            val delLi = artLb.filter(ele => ele.getChangeType == StateChangeType.DELETE)
            delLi.foreach(delArt => { sdCUDGlue.doDelete(delArt, filterEnty, con) })

            /*Add article insertion */
            val addLi = artLb.filter(ele => ele.getChangeType == StateChangeType.ADD)
            addLi.foreach(addArt => { sdCUDGlue.doAddArt(addArt, filterEnty,isExpReq, con) })

            /*QU_UPD  operation */
            val quUpdLi = artLb.filter(ele => ele.getChangeType == StateChangeType.UPDATE)
            quUpdLi.foreach(quUpdArt => { sdCUDGlue.doQtyUpd(quUpdArt, filterEnty, con) })
            
             /*DAT_UPD  operation  */
            val datUpdLi = artLb.filter(ele => ele.isDelDayChanged)
            if(datUpdLi.size >0)  datUpdLi.foreach(datUpdArt => { sdCUDGlue.doDelDayUpd(datUpdArt, filterEnty, con) })
              		
            
          }
        }

      } // end of if check 

      /* Commit the total transaction */
      con.commit()
    } catch {
      case e: Exception => {
        retResult = -1
        log.error(" OMSDReadGlue()=>Data sync operation of Article /store  save/update is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
	  log.info(s"${RootAppConstants.TRANS_END} OMSD doSync process ended.")
    } //end of try
    retResult
  } //end of doSync	 
  
  /*get the NEW and fresh distribution  articles */
  def getSelectedAddArticles( tidProjArtIds:String): ListBuffer[OMSDArticleEntity] = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMSD getSelectedAddArticles process started.")
    var con:Connection=null
    var newDistArts = new ListBuffer[OMSDArticleEntity]
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    try {
       con = RootApp.datasource.getConnection()
      if (filterEnty != None) {

        /* Get the In Memory Article Information */
        try {
          articleMD = RootApp.proxyMD.getArticleInfoMap(filterEnty.get.getDelDate)
        } catch {
          case e: Exception => {
            throw new Exception("  In memory data not loaded.Please contact Administrator...")
          }
        }

        /*get all the available articles for the fresh distribution*/
        newDistArts    = getAddedArts(tidProjArtIds,con)
        
        
        /*filter the article based on the stock order assortment */
        if (newDistArts.size > 0) newDistArts=filterArticles(newDistArts, articleMD)
        

        /*set the additional  article information */
        if (newDistArts.size > 0) setArticleInfo(newDistArts, articleMD, con)

        /*apply filter for sgNr,artDesc,subSysNr */
        if (newDistArts.size > 0) newDistArts = applyArtFilter(newDistArts)

        /*set the additional  article information */
        if (newDistArts.size > 0) buildArtDcStRelation(newDistArts)

        /*set the moq and factor for the article and DC combination		 	 */
        log.debug("Start setSuppMOQAndFactor ...Call=>")
        if (newDistArts.size > 0) setSuppMOQAndFactor(newDistArts, con)
        log.debug("After setSuppMOQAndFactor ...Call=>")
	
	 /*set packing type information details*/
         log.debug("Start setpackingType ...Call=>")
        if (newDistArts.size > 0) setVAInfo(newDistArts, con)
        log.debug("After setpackingType ...Call=>")
		
        /*set the mms bubp price 	 */
        log.debug("Start setBUBP ...Call=>")
        if (newDistArts.size > 0) setBUBP(newDistArts, con)
        log.debug("After setBUBP ...Call=>")

        /*set the available qty at article and dc level 	 */
        log.debug("Start setAvailQty ...Call=>")
        if (newDistArts.size > 0) setAvailQty(newDistArts, con)
        log.debug("After setAvailQty ...Call=>")

        ArticleAdditionalInfoUtil.setOMArtAddlInfo(newDistArts,con)
        
        debugInfo(newDistArts)

        log.info("End getNewDistArticles()")

      } // end of  filterEnty != None
    } catch {
      case e: Exception => {
        log.error(" getFreshArticles() operation is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if(con !=null)con.close()
	  log.info(s"${RootAppConstants.TRANS_END} OMSD getSelectedAddArticles process ended.")
    } //end of try	  
    newDistArts
  } // end of getFreshArticles
  
   /**To get the Store number and store name by store hierlfd  */
  def getStoreIDByHierlfd(hierlfd: Int) = {
    var rs: java.sql.ResultSet = null
    var pStmt:PreparedStatement = null 
    var store = 0
    var storeName = ""
    val con = RootApp.datasource.getConnection()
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
      if(con != null) con.close
    } //end of finally
    (store,storeName)
  } //end of getStoreIDByHierlfd 
  
  
  
  
  /*logging the info*/
  def debugInfo(lbArtEnt: ListBuffer[OMSDArticleEntity]) = {
    log.debug("==================Start Debug Information=======================================")

    lbArtEnt.foreach(artEle => {
      log.debug(" artNr:" + artEle.art + " varnr:" + artEle.variant + " gebiNr:" + artEle.gebi + " projArtId:" + artEle.projArtId 
    		  	+" mmsBubp:"+artEle.mmsBubp + " moq:"+artEle.moq+" factor:"+artEle.ordFactor 
    		  	+" status:"+artEle.distOrdStatus +" ordNo:"+artEle.ordNo
    		  //	+" remQty:"+artEle.remQty 
    		  	+ " availQty:"+artEle.availQty
    		  	+"  artTID:"+artEle.tid
    		  )
      artEle.stores.foreach(stEle =>{
        log.debug(" SID:"+stEle.sid+" stHierLfd:"+stEle.hier_lfd +" assignedQty1:"+stEle.distQty1 +" assignedQty2:"+stEle.distQty2+" assignedQty3:"+stEle.distQty3+" assignedQty4:"+stEle.distQty4
                  +"  stTid:"+stEle.tid +" stTIDLIEF:"+stEle.tid_lief )
      })
    })
    log.debug("=====================End Debug Information=======================================")

  } //end of debugInfo	

  def setFilterNewDistStatus(isNew:Boolean) {
    filterEnty.get.isNewDist_=(isNew)
  }

  
  /*To set share value of each store*/
  def setStoreShareValue(distArticles: ListBuffer[OMSDArticleEntity], puar: Int) = {
    val shareValuesMap = RootApp.getDistStList(puar)
    val storeKey = (storeEnty: OMSDStoreEntity) => {
      val share = shareValuesMap.getOrElse(storeEnty.hier_lfd, 0f)
      storeEnty.setStoreShare_=(share)
      storeEnty
    }
    distArticles.foreach(eleArt => {
      val listOfStores = eleArt.stores.map(storeKey(_)).filter(_.getStoreShare > 0)
      val allStoresShare = listOfStores.foldLeft(0f)(_ + _.getStoreShare)
      listOfStores.foreach(eleSt => {
        val storePercent = UFMUtils.getStoreDistPercentage(eleSt.getStoreShare, allStoresShare)
        eleSt.setStoreDistPercentage_=(storePercent)
      })

    })
  }
  
  /*========================All Sql Queries ======================================= */

  /* Query to get NEW/EPR/EXP distributions  */
  val qry4DistArticles = """
						      select
                                     
                                    zlb.art_nr                 as artNo
                                    ,zlb.var                    as varNo
                                    ,zlb.gebi_nr                as gebiNo
                                    ,zlb.subsys_art_nr          as subSysNo
                                    ,dist.LAGER_LIEF_NR         as dcNo
                                    
                                    ,zbv.miab_menge             as moq
                                    ,zbv.vielfach_kz            as ordFactor                                    
                                    ,zlb.ek_preis_eur           as ufmPrice
                                    ,zlb.bestell_nr             as ordNo
                                    ,nvl(zbv.status_export_mdls,' ')     as distOrdStatus
                                    ,nvl(zbv.status,' ')        as distUpdStatus
                                    ,stoc.bestell_dat           as stocOrdDay 
                                    ,stoc.liefer_dat            as stocDelDay                                     
                                    ,dist.liefer_dat            as distDelDay 
		  							,dist.liefer_dat_letzt      as oldDistDelDay
                                    ,dist.bestell_dat           as distOrdDay    
                                    ,stoc.lief_nr               as suppNo
		  							,ll.match_name              as suppName
                                    ,zlb.bestell_menge          as ordQty
                                    ,zlb.liefer_menge           as phyQty
                                    ,zlb.verteilte_menge        as distQty
                                    ,akt_menge_1                as akt_menge_1
                                    ,akt_menge_2                as akt_menge_2    
                                    ,akt_menge_3                as akt_menge_3
                                    ,akt_menge_4                as akt_menge_4
                              
                                    ,zbv.projektartikel_xd_id   as projArtId
                                    ,dist.hier_lfd              as stHiefLfd                                    
                                    ,zbv.tid                    as tid
                                    ,zbv.tid_lief               as tid_lief
		  							,zbv.markt_bestell_nr_1     as salesOrdNr1
		  							,( akt_menge_1 +akt_menge_2+akt_menge_3+akt_menge_4)  as orgAssQty
		  							, zbv.export_nummer       as expNr
		  							, zbv.markt_bestell_vorbest_xd_id as legacyId 
		  							 ,stoc.projekt_vl_xd_id      as projectVLId
		  							 , stoc.projekt_xd_id as projId
		  							,dist.bestell_typ as distBestellTyp
                    ,decode( zlb.artikel_status,null,' ',zlb.artikel_status ) as artStatus
                    ,  pa.IBC_KZ as IBC_KZ
                            from  zb_bestellung stoc
                            ,zb_bestellung dist 
                            ,zb_lief_bestellung zlb
                            ,zb_bkz_verteilung zbv
                            ,zb_projektartikel_xd pa
		  					,li_lieferant ll 
                            where  1=1 
                            and   pa.projektartikel_xd_id=zlb.projektartikel_xd_id
		  					and stoc.lief_nr             = ll.lief_nr
                            and zbv.tid                  = dist.tid 
                            and stoc.tid                 = zlb.tid
                            and zlb.tid                  = zbv.tid_lief
                            and zbv.projektartikel_xd_id = zlb.projektartikel_xd_id
							and stoc.bestell_typ = 'STOC'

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
                                    ,stoc.bestell_dat           as stocOrdDay 
                                    ,stoc.liefer_dat            as stocDelDay                                     
                                    ,stoc.lief_nr               as suppNo
    								,ll.match_name              as suppName
                                    ,zlb.bestell_menge          as ordQty
                                    ,zlb.liefer_menge           as phyQty
                                    ,zlb.verteilte_menge        as distQty
                                    ,zlb.projektartikel_xd_id   as projArtId
                                    ,zlb.tid                    as tid
                                    ,stoc.projekt_xd_id         as projectId
                                    ,stoc.projekt_vl_xd_id      as projectVLId
    , pa.IBC_KZ as IBC_KZ
                            from  zb_bestellung stoc
                            ,zb_lief_bestellung zlb
                             ,zb_projektartikel_xd pa
     						,li_lieferant ll  
                            where  1=1 
                            and   pa.projektartikel_xd_id=zlb.projektartikel_xd_id
                             and stoc.lief_nr          = ll.lief_nr                              
    						 and stoc.tid              = zlb.tid
                             and stoc.bestell_status   =  '"""+STATUS_EXP+"""' 
                             and stoc.bestell_typ      =  '"""+STOC_TYP+"""'
                            -- and ( zlb.artikel_status not in ( '"""+STATUS_CLO+"""','"""+STATUS_ADD+"""','"""+STATUS_PR_UPD+"""','"""+STATUS_QU_UPD+"""','"""+STATUS_PRE_DEL+"""','"""+STATUS_DEL+"""'  )  or zlb.artikel_status is null )
                             and nvl( decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) ,0) >0                             
				"""

  val qry4FreshDistArticlesWhereClause = filterEnty.get.isrecievedOrders match {
    case true => "and zlb.artikel_status = 'GRE'"
    case false => """and ( zlb.artikel_status not in ( '"""+STATUS_CLO+"""','"""+STATUS_ADD+"""','"""+STATUS_PR_UPD+"""','"""+STATUS_QU_UPD+"""','"""+STATUS_PRE_DEL+"""','"""+STATUS_DEL+"""'  )  or zlb.artikel_status is null )"""  
  }
                            
  /* To fetch the articles related to selected articles in add article operation  */                             
  val qry4AddedArticles = qry4FreshDistArticles   +  qry4FreshDistArticlesWhereClause           
                             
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

  /*
  * TO get bubp price
  */
  val tempCalcBUBPQuery = """
  			insert all into  zb_temp_calc_bubp 
			select ma.art_nr
			      ,ma.var 
			      ,ma.lief_nr
			      ,ma.stgrp_eur   
			      ,ma.gueltig_ab
			      ,ma.gueltig_bis
			from  ma_var_lief_dat ma ,zb_temp_artvargebi tmp
			where 1               = 1   
	  		and ma.art_nr       = tmp.art_nr
			and ma.var          = tmp.var 
		"""

  /*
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

  /*
  * TO get bubp price
  */
  val bubpPriceQuery = """
					select   mvld.stgrp_eur  as bubpPrice   
					from  li_lts_bewertung_ek_preis ll                                            
				         ,  zb_temp_calc_bubp  mvld  ---ma_var_lief_dat mvld
					where 1              = 1  
	  				and    ll.lief_nr = mvld.lief_nr
				  	and    mvld.art_nr  = ?
				  	and    mvld.var     = ? 
				  	and    mvld.lief_nr = ?
				 	and    trunc( ? ) between trunc(ll.gueltig_ab) and trunc(ll.gueltig_bis)
				  	and    trunc (  decode (ll.bew_bubp, 1, ?
				                                       , 2, ?
				                                          ,?
				                          )      
				                ) 
				        between trunc(mvld.gueltig_ab) and trunc(mvld.gueltig_bis)
					"""
    
     /*
  * Query to get the packing type information
  */
  val vaQry = """
        select UC4_VERP_ART  as va
       from  MA_GEBI_LOG_DAT
       where 1=1 
       and trunc( ?) between trunc( gueltig_ab) and trunc( gueltig_bis) 
       and art_nr = ?
       and gebi_nr = ?
    """
	
/**
  * Get the available stock at article and DC level
  */
  def availQtyQry():String = {
    
    val result = """
						 SELECT
						    zlb.art_nr        as artNr
						   ,zlb.var           as varNr
						   ,zlb.gebi_nr       as gebiNr
						   ,zb.lager_lief_nr  as dcNr
						, zb.bestell_nr as orderNr,
                NVL( DECODE(NVL(zlb.artikel_status,'EXP'), 'EXP', 
            (NVL(zlb.BESTELL_MENGE, 0) - NVL(zlb.VERTEILTE_MENGE, 0)), (NVL(zlb.LIEFER_MENGE, 0) - NVL(zlb.VERTEILTE_MENGE, 0))),0) AS availQty
						 FROM 
						       zb_bestellung zb
						       ,zb_lief_bestellung zlb
						  WHERE 1               		  = 1   
						  AND   zb.tid          		  = zlb.tid
						  AND   UPPER(zb.BESTELL_TYP)     = '"""+STOC_TYP+"""'
						  AND   UPPER(zb.BESTELL_STATUS)  = '"""+STATUS_EXP+"""'
 						 -- AND (UPPER(zlb.artikel_status) in ( '"""+STATUS_GRE+"""','"""+STATUS_EXP+"""') 
    						--	OR  zlb.artikel_status is null)
                AND zb.liefer_dat <= TRUNC(?) 

    			"""
    	result
  }
  
   val availQtyWhereClause = filterEnty.get.isrecievedOrders  match {
    case true => "AND zlb.artikel_status='GRE' "
    case false => """AND (UPPER(zlb.artikel_status) in ( '"""+STATUS_GRE+"""','"""+STATUS_EXP+"""') OR  zlb.artikel_status is null)"""
  }
    
/*
  * Query to get split allowed at store level
  */
  val isSplitAllowedQry ="""
							    select rb.kz_liefersplit  as kz_liefersplit 
								from zb_rt_bkz2_view rb
								where 1=1
								and trunc(sysdate) between trunc(rb.gueltig_ab) and trunc(rb.gueltig_bis)
								and hier_lfd   = ?
  			
    """   
    
 
    /*get the project vl id for project id*/
    val  qry4projVLID ="""
      
       						select zpv.PROJEKT_VL_XD_ID   as VALUE 
      						from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp  
      						where  1=1 
      						and zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID  
      						and zp.status != 'CLO' 
      						and zp.PROJEKT_XD_ID = ?
      				"""
      

    
  /*
  * Query to get maximum splits at article level
  */
  val maxSplitAtArtLevelQry ="""
    						select 
							nvl(anz_teil_lief,0) as maxSplit
							from ma_var_log_dat mv 
	  					    where 1=1
							and trunc(sysdate) between trunc(mv.gueltig_ab) and trunc(mv.gueltig_bis)
							and art_nr =   ?
							and var    =   ?
  			
    """        
    
  val openStockQuery   = """
     
   						select  
                             naba.art_nr as artNr
                            ,naba.var as varNr
                            ,naba.ek_gebi_nr as ekGebiNr
                            ,NVL(naba.menge_stk, 0) as openStock 
                            ,naba.hier_lfd as storeHierLfd
                            from  
                             NW_ART_BESTAND_AKT naba 
                            ,ma_nww_aufl_dat  mnad 
                            ,ZB_TEMP_ARTVARGEBI  t                            
                            where 1             = 1 
                            and naba.bkz_grp    =  ( 
                                                     SELECT  bkz_grp
                                                      FROM  nw_t_hier_gruppe
                                                     WHERE 1=1 
                                                      AND whoami    =(SELECT inhalt_number
                                                                        FROM nw_t_param_wert
                                                                       WHERE name = 'WHOAMI'
                                                                         AND id   = 1
                                                                       )
                                                       AND  hier_lfd  =        naba.hier_lfd
                                                       AND  trunc(sysdate)  BETWEEN  trunc(gueltig_ab)       AND  trunc(gueltig_bis)
                                                       AND rownum =1
                            )
                            
                            
                            
                            and naba.bestand_art_sl =1     
                            and naba.art_nr     = t.art_nr
                            and naba.var        = t.var
                            and naba.ek_gebi_nr = t.gebi_nr

                            and naba.art_nr     = mnad.art_nr
                            and naba.var        = mnad.var
                            and naba.ek_gebi_nr = mnad.ek_gebi_nr
                            
                            and naba.hier_lfd   = mnad.hier_lfd 
                            
                            and naba.vk_gebi_nr = mnad.vk_gebi_nr
                             
                            and  mnad.sperr_stat <= 2 
                            
                            and  trunc(sysdate) between trunc(mnad.gueltig_ab) and trunc(mnad.gueltig_bis)
     """   

    
val openStockQuery4Article   = """
     
   						select  
                            NVL(naba.menge_stk, 0) as openStock 
                            ,naba.hier_lfd as storeHierLfd
                            from  
                             NW_ART_BESTAND_AKT naba 
                            ,ma_nww_aufl_dat  mnad 
                            where 1             = 1 
                            and naba.bkz_grp    =  ( 
                                                     SELECT  bkz_grp
                                                      FROM  nw_t_hier_gruppe
                                                     WHERE 1=1 
                                                      AND whoami    =(SELECT inhalt_number
                                                                        FROM nw_t_param_wert
                                                                       WHERE name = 'WHOAMI'
                                                                         AND id   = 1
                                                                       )
                                                       AND  hier_lfd  =        naba.hier_lfd
                                                       AND  trunc(sysdate)  BETWEEN  trunc(gueltig_ab)       AND  trunc(gueltig_bis)
                                                       AND rownum =1
                            )
                            
                            
                            
                            and naba.bestand_art_sl =1     
                            and naba.art_nr     = mnad.art_nr
                            and naba.var        = mnad.var
                            and naba.ek_gebi_nr = mnad.ek_gebi_nr
                            
                            and naba.hier_lfd   = mnad.hier_lfd 
                            
                            and naba.vk_gebi_nr = mnad.vk_gebi_nr
                             
                            and  mnad.sperr_stat <= 2 
                            
                            and  trunc(sysdate) between trunc(mnad.gueltig_ab) and trunc(mnad.gueltig_bis)
                            and naba.art_nr     = ?
                            and naba.var        = ?
                            and naba.ek_gebi_nr = ?
     """          
    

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
 val getStoreIDQry = """select distinct bkz, bname from zb_rt_bkz2_view where hier_lfd = ? and rownum =1"""
}//end of class.