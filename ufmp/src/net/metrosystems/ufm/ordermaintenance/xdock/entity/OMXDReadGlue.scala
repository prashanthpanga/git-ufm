package net.metrosystems.ufm.ordermaintenance.xdock.entity

import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants.{BBXD_TYP_UI,RUSU_TYP,STATUS_ADD,RUSH_TYP_UI ,STATUS_DAT_UPD,STATUS_PRE_DEL,STATUS_DEL,STATUS_EXP}
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.ufm.ordermaintenance.entity.OMUtilGlue
import net.metrosystems.ufm.ordermaintenance.entity.SuppResultEntity
import net.metrosystems.base.web.RootAppConstants.STATUS_NEW
import net.metrosystems.ufm.common.util.ArticleAdditionalInfoUtil
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.project.entity.ProjectEntity
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import net.metrosystems.ufm.common.masterdata.ArtDCStoreInfoGlue
import net.metrosystems.ufm.supplierassignment.entity.SAUtilGlue
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import net.metrosystems.ufm.common.util.MRPUtils
import java.sql.CallableStatement
import scala.collection.JavaConverters._
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.masterdata.DCInfoEntity
import java.util.Calendar
import java.util.concurrent.TimeUnit
import scala.util.control.Breaks._
import net.metrosystems.base.util.UFMLogger
import OMXDReadGlue.log

object OMXDReadGlue {
  val log = UFMLogger.namedLog(classOf[OMXDReadGlue].getCanonicalName()) 
}
/**
 * Glue class, for OrderManintenance read operations.
 */
@serializable
class OMXDReadGlue(filterEnty: Option[OMFilterEntity]) extends DBGlue[OMXDFlatEntity] {
  
  def defaultMapping = (rs: ResultSet) => {
    new OMXDFlatEntity(
      rs.getInt("artNo"), rs.getInt("varNo"), rs.getInt("gebiNo"), rs.getInt("subSysNo"), 
      rs.getFloat("dcMoq"),rs.getBoolean("dcOrdFactor")
      ,rs.getInt("dcNo") , rs.getFloat("ufmPrice"), rs.getLong("ordNo")
      , rs.getString("ordStatus"),rs.getString("distOrdStatus"),rs.getString("distUpdStatus")
      , rs.getDate("stocOrdDay"),  rs.getDate("stocDelDay") 
      , rs.getDate("distDelDay"),  rs.getDate("distOrdDay"),  rs.getInt("suppNo"),rs.getString("suppName")
      , rs.getFloat("akt_menge_1"), rs.getFloat("akt_menge_2"), rs.getFloat("akt_menge_3"), rs.getFloat("akt_menge_4")
      , rs.getInt("projArtId"),  rs.getLong("salesOrdNr1"),rs.getFloat("orgAssQty"), rs.getInt("expNr"),rs.getString("ordType")  , rs.getInt("stHiefLfd"), rs.getLong("tid"), rs.getLong("tid_lief") , rs.getLong("projId") ,rs.getDate("oldStocDelDay") 
      , if(rs.getInt("IBC_KZ")==1)true else false
      , rs.getInt("wws_status_head")
			, rs.getInt("wws_status_child")
   )
      
  } // end of  defaultMapping() 

  var utilGlue:Option[OMUtilGlue] = None		
  
  
    
  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: OMXDFlatEntity) = {}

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

  val sdCUDGlue = new OMXDCUDGlue()
  def setSplitOrdAllowed(blnSplitAllowed: Boolean )  = {
     filterEnty.isDefined match {
       case true => filterEnty.get.splitOrdAllowed_=(blnSplitAllowed)
       case _ => /*Do nothing */
     }
  }
  /*get the article to display in UI */
  def getArticles(extWhereClause:String = ""): ListBuffer[OMXDArticleEntity] = {
    val con = RootApp.datasource.getConnection()
    utilGlue = Some(new OMUtilGlue())
    var lbExpDistArt = new ListBuffer[OMXDArticleEntity]
    try {
      con.setAutoCommit(false)
      log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD getArticles process  started."); val startTime = getLogTime
      lbExpDistArt = if (filterEnty != None && filterEnty.get.isNewDist) getArticles4Rush(con)
      else getXDockArtList(con, extWhereClause)
      log.info(s"${RootAppConstants.TRANS_END} OMXD getArticles process ended."+ getLogDuration(startTime))
      ArticleAdditionalInfoUtil.setOMArtAddlInfo(lbExpDistArt,con)      
      
     // debugInfo(lbExpDistArt)
      /* Commit the total transaction */
      con.commit()
      log.info("End getArticles")
    } catch {
      case e: Exception => {
        log.error(" OMXDReadGlue() => getArticles() operation is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
     // utilGlue.get.closeStatements; 
      utilGlue = None
      if (con != null) con.close()
    } //end of try	  
    lbExpDistArt
  } // end of getArticles

  
  
  
   def calLeadtimeCorrDelDateForDC(dcNum:Int, ordDay: Date, delDay: Date): Date = {
     var stmt: CallableStatement = null
     val con = RootApp.datasource.getConnection()
    // var rs: ResultSet = null
    // var validDelDayDc:java.util.Date=null
    
    /** Get the In Memory Article Information */
    try {
      log.debug("Start exportPredOrders ...")

      stmt = con.prepareCall("{? = call zb020k01.GET_DC_DEL_DATE(?,?,?)}")
      log.debug(" calLeadtimeCorrDelDateForDC: function  call zb020k01.GET_DC_DEL_DATE(?,?,?) ")
       //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.DATE)
      //set Input parameters
      stmt.setInt(2, dcNum)
      stmt.setDate(3, DateUtil.toSqlDate(ordDay))
      stmt.setDate(4, DateUtil.toSqlDate(delDay))
      // Execute the procedure call 
       stmt.execute()
      val msg = stmt.getDate(1)
      println(msg)
      msg
    } catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if(con!=null) con.close()
    } //end of finally
  } //end of calLeadtimeCorrDelDateForDC

  
  def checkvalidDelDateForDC(dcNum:Int, ordDate:Date, delDay: Date): (String,String) = {
     var stmt: CallableStatement = null
     val con = RootApp.datasource.getConnection()
    
    /** Get the In Memory Article Information */
    try {
      stmt = con.prepareCall("{call zb020k01.VALIDATE_DC_DEL_DATE(?,?,?,?)}")
      log.debug(" checkvalidDelDateForDC: procedure  call zb020k01.VALIDATE_DC_DEL_DATE(?,?,?) ")
      
     //set Input parameters
      stmt.setInt(1, dcNum)
      stmt.setDate(2, DateUtil.toSqlDate(ordDate))
      stmt.setDate(3, DateUtil.toSqlDate(delDay))
      //set out parameters
      
      stmt.registerOutParameter(4, java.sql.Types.DATE)
        

      // Execute the procedure call 
       stmt.execute()
      var nextValidDate= DateUtil.df.parse(DateUtil.df.format(stmt.getDate(4)))
      val validOrNot = if(DateUtil.isSameDay(delDay, nextValidDate)) "true" else "false"
      
      (validOrNot,DateUtil.df.format(nextValidDate))
    } catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally
  } //end of checkvalidDelDateForDC

  /* Prepare the EXP/EPR  distributed  article list  for BBXD/RUSH  */
  private def getXDockArtList(con: Connection, extWhereClause:String = ""): ListBuffer[OMXDArticleEntity] = {
    var xDockArts = new ListBuffer[OMXDArticleEntity]
    var dcMD = new scala.collection.immutable.HashMap[Int, DCInfoEntity]
        
    try {
      if (filterEnty != None) {
        dcMD = RootApp.proxyMD.getDCInfoMap()

        /*get the already distributed articles which are in EPR and EXP status  */
        xDockArts = getXDockArticles(extWhereClause)

        /*set the additional  article information */
        if (xDockArts.size > 0) setArticleInfo(xDockArts, con)

        /*store relation building */
        filterEnty.get.isRushType match {
          case true => if (xDockArts.size > 0) buildArtDcStRelation(xDockArts,con)
          /*In case of BBXD process set the store information for the already existing store from the DB */
          case _ => if (filterEnty.get.isBbxdType) if (xDockArts.size > 0)  setStInfo(xDockArts,con)
        } // end of match 
        
        //ufm-117
        /* set the DC Entites to the article for Rush or set the moq and factor for the article and DC combination for BBXD */
        log.debug("Start buildDcentitesForArticle ...Call=>")
        if (xDockArts.size > 0 /*&& filterEnty.get.isRushType*/) buildDcentitesForArticle(xDockArts,dcMD,con)
        log.debug("After buildDcentitesForArticle ...Call=>")
        
        /*apply filter for sgNr,artDesc,subSysNr */
        if (xDockArts.size > 0) xDockArts = applyArtFilter(xDockArts)
        
        /* set the DC Entites to the article for Rush or set the moq and factor for the article and DC combination for BBXD */
        log.debug("Start setDCMOQAndFactor ...Call=>")
        if (xDockArts.size > 0) setDCMOQAndFactorRush(xDockArts, con)
        log.debug("After setDCMOQAndFactor ...Call=>")
        
        
         /*set the Supplier name for the article 	 	 */
        log.debug("Start setSupplierName ...Call=>")
        if (xDockArts.size > 0) xDockArts = setSupplierName(xDockArts, con)
        log.debug("After setSupplierName ...Call=>")

        /*set the moq and factor for the article and supplier combination		 	 */
        log.debug("Start setSuppMOQAndFactor ...Call=>")
        if (xDockArts.size > 0) setSuppMOQAndFactor(xDockArts, con)
        log.debug("After setSuppMOQAndFactor ...Call=>")

        
        /*set packing type information details*/
         log.debug("Start setpackingType ...Call=>")
        if (xDockArts.size > 0) setVAInfo(xDockArts, con)
        log.debug("After setpackingType ...Call=>")
        
        /* setting the BUBP price for the order entity  */
        log.debug("Start setBUBP ...Call=>")
        if (xDockArts.size > 0) setBUBP(xDockArts, con)
        log.debug("End setBUBP ...  Call=>")

        /* set split information at store level and article level 	 */
        /*log.debug("Start setIsSplitAllowedAndMaxSplitInfo ...Call=>")

        if (xDockArts.size > 0) setIsSplitAllowedAndMaxSplitInfo(xDockArts, con)
        log.debug("End setIsSplitAllowedAndMaxSplitInfo ...  Call=>")*/
        
        if(xDockArts.size>0)xDockArts=xDockArts.map{
          ele=>{
            ele.orgUfmOrdPrice_=(ele.mmsBubp)
              ele
            }
        }
        setStatus4Wait(xDockArts)
        /* set store  stock information 
        log.debug("Start setOpenStoreStock ...Call=>")
        if (xDockArts.size > 0) setOpenStoreStock(xDockArts, con)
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
    } //end of try	  
    xDockArts
  } // end of getDistArticles
/*ufm-117 removed order no , order status, tid, dist ord sttaus from art enty as we are dealing with multiple dcs for Rush New*/
  val omArtFunc = (omfEnty: OMXDFlatEntity) => {
    var enty: OMXDArticleEntity = null
    (filterEnty.get.isNewDist && paxdSupList.contains(omfEnty.suppNo)) match {
      case true => {
        enty = OMXDArticleEntity(0, omfEnty.art, omfEnty.variant, omfEnty.gebi, omfEnty.ufmOrdPrice, 0, 1f, false, 1, false, "", "", omfEnty.stocDelDay, omfEnty.stocOrdDay, omfEnty.distDelDay,
          omfEnty.distOrdDay, omfEnty.suppNo, omfEnty.suppName, omfEnty.projArtId, 0, omfEnty.ufmOrdPrice)
        enty.oldStocDelDay = omfEnty.oldStocDelDay
        enty.orgDistDelDay = omfEnty.distDelDay
        enty.setIBCheck_=(omfEnty.IBCcheck)

      }
      case false => {
        (filterEnty.get.isXDType) match {
          case true => {
            enty = OMXDArticleEntity(0, omfEnty.art, omfEnty.variant, omfEnty.gebi, omfEnty.ufmOrdPrice, 0, 1f, false, 1, false, "", "", omfEnty.stocDelDay, omfEnty.stocOrdDay, omfEnty.distDelDay,
              omfEnty.distOrdDay, omfEnty.suppNo, omfEnty.suppName, omfEnty.projArtId, 0, omfEnty.ufmOrdPrice)
            enty.oldStocDelDay = omfEnty.oldStocDelDay
            enty.orgDistDelDay = omfEnty.distDelDay
            enty.setIBCheck_=(omfEnty.IBCcheck)
//            enty.ordFlagWWS_=(omfEnty.wws_head_status)
//            enty.distFlagWWS_=(omfEnty.wws_child_status)

          }

          case _ => /*{
            enty = OMXDArticleEntity(0, omfEnty.art, omfEnty.variant, omfEnty.gebi, omfEnty.ufmOrdPrice, 0, 1f, false, 1, false, "", "", omfEnty.stocDelDay, omfEnty.stocOrdDay, omfEnty.distDelDay,
              omfEnty.distOrdDay, omfEnty.suppNo, omfEnty.suppName, omfEnty.projArtId, 0, omfEnty.ufmOrdPrice)
            enty.oldStocDelDay = omfEnty.oldStocDelDay
            enty.orgDistDelDay = omfEnty.distDelDay
            enty.setIBCheck_=(omfEnty.IBCcheck)
            enty.ordFlagWWS_=(omfEnty.wws_head_status)
            enty.distFlagWWS_=(omfEnty.wws_child_status)
          }*/

        }

      }

    }
    enty
  }
  
  
/* Ufm 117 we have included ord no, ord status and dist ord status to store entity */
   val omStFunc = (omfEnty: OMXDFlatEntity) => {
	val enty= OMXDStoreEntity(0, "", omfEnty.salesOrdNo, true, omfEnty.orgDistQty, omfEnty.distQty1, omfEnty.distQty2, omfEnty.distQty3, omfEnty.distQty4, omfEnty.distUpdStatus, omfEnty.stHierLfd, omfEnty.tid, omfEnty.tid_lief, omfEnty.ordNo, omfEnty.dcNo, 0, omfEnty.ordStatus, omfEnty.distOrdStatus)
    enty.distFlagWWS_=(omfEnty.wws_child_status)
    enty.ordFlagWWS_=(omfEnty.wws_head_status)
    enty
  }
    /*(omfEnty: OMXDFlatEntity) => (filterEnty.get.isNewDist) match {
          case true => {
               OMXDStoreEntity(0, "", omfEnty.salesOrdNo, true, omfEnty.orgDistQty, omfEnty.distQty1, omfEnty.distQty2, omfEnty.distQty3, omfEnty.distQty4, omfEnty.distUpdStatus, omfEnty.stHierLfd, omfEnty.tid, omfEnty.tid_lief,omfEnty.ordNo,omfEnty.dcNo,0,omfEnty.ordStatus,omfEnty.distOrdStatus)
           }
          case _ => {
               OMXDStoreEntity(0, "", omfEnty.salesOrdNo, true, omfEnty.orgDistQty, omfEnty.distQty1, omfEnty.distQty2, omfEnty.distQty3, omfEnty.distQty4, omfEnty.distUpdStatus, omfEnty.stHierLfd, omfEnty.tid, omfEnty.tid_lief)
 
          }
  }
            */
    
    
  val omArtWithStFunc = (omsdfEnty: OMXDArticleEntity, liFlatEnty: List[OMXDFlatEntity]) => { omsdfEnty.stores_=(ListBuffer().++=:(liFlatEnty.map(omStFunc(_))))
    (liFlatEnty.headOption != None) match { case true => omsdfEnty.projId_=(liFlatEnty.head.projId);omsdfEnty.ordType_=(liFlatEnty.head.ordType); case _ => /**/} 
     omsdfEnty 
     }

  /*get the EPR/EXP status distributed articles for BBX/RUSH */
  private def getXDockArticles(extWhereClause:String = ""): ListBuffer[OMXDArticleEntity] = {
    var lbExpDistArt = new ListBuffer[OMXDArticleEntity]
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD getXDockArticles process  started."); val startTime = getLogTime
    var qry4Exp = qry4XDockArticles + filterEnty.get.getOMXDockWhereClause() + qry4XDockArticlesExtension
    
    (extWhereClause != null && extWhereClause.trim().nonEmpty) match { case true =>  qry4Exp = (qry4XDockArticles + extWhereClause + qry4XDockArticlesExtension) ;  case false => /*Do nothing  */}
    
    log.debug(" getXDockArticles() qry4Exp:=>" + qry4Exp)
    /*get all the flat order entities */
    var flatLb = _load(qry4Exp, Nil)
    log.debug(" getXDockArticles()=> before flatLb size "+flatLb.size  )
    
     if (filterEnty.get.assortment != null && !filterEnty.get.assortment.equals("")) {
     flatLb = flatLb.filter(eleArt => eleArt.projId == filterEnty.get.getAssortmentID )
    }
    /*filter the puar releted  assortments */
    //val lbAsst = filterEnty.get.assrtPuarDbList.filter(ele=>ele.puar == filterEnty.get.puar)
    val lbAsst = filterEnty.get.assrtPuarDbList.toList.filter { ele => ele.puar == filterEnty.get.puar }
    /*get all the project id's*/
    val lbProj = lbAsst.map(ele => (ele.projektID)).toList
    log.debug(" lbProj size "+lbProj.size  )
    
    flatLb = flatLb.filter(ele => lbProj.contains(ele.projId))    
    
    log.debug(" getXDockArticles()=> after  flatLb size "+flatLb.size  )
    
    /*prepare article and its store list */
      
    lbExpDistArt = ListBuffer().++=:(flatLb.groupBy(omArtFunc).map(ele => omArtWithStFunc(ele._1, ele._2)).toList)
//     setStatus4Wait(lbExpDistArt)
     log.info(s"${RootAppConstants.TRANS_END} OMXD getXDockArticles process ended."+ getLogDuration(startTime))
    lbExpDistArt
  } // end of  getXDockArticles
  
   def setStatus4Wait(lbExpDistArt: ListBuffer[OMXDArticleEntity])={
    lbExpDistArt.foreach ( art => {
      art.dcEntities.foreach ( ele => {
      if(ele.ordStatus==RootAppConstants.STATUS_DAT_UPD && ele.ordFlagWWS>1) ele.ordStatus_=(RootAppConstants.STATUS_EXP)
      else if(ele.ordStatus==RootAppConstants.STATUS_PRE_DEL && ele.ordFlagWWS>1) ele.ordStatus_=(RootAppConstants.STATUS_DEL)
      else if(ele.ordFlagWWS==1 && ele.ordStatus!=RootAppConstants.STATUS_EXP &&ele.ordStatus!="") ele.ordStatus_=(RootAppConstants.STATUS_WWS)
      })
    })
  }
   
   def getLogTime():Date = Calendar.getInstance().getTime()
  
  def getLogDuration(stDt:java.util.Date):String = {
    var result = " Duration - hh:mm:ss = 0:0:0"  
    val millis = Math.abs(Calendar.getInstance().getTime().getTime() - stDt.getTime());
    result = "  Duration - hh:mm:ss = 0:" +   (TimeUnit.MILLISECONDS.toMinutes(millis)) + ":" + (millis / 1000) % 60 
    result
  } 
   
  /*get the articles for the RUSH ordering  */
  private def getArticles4Rush(con: Connection): ListBuffer[OMXDArticleEntity] = {
    var rushArts = new ListBuffer[OMXDArticleEntity]
    var mdRushArts = new ListBuffer[OMXDArticleEntity]
    var dcMD = new scala.collection.immutable.HashMap[Int, DCInfoEntity]
    log.info(s"${RootAppConstants.TRANS_BEGIN} getArticles4Rush OM  process started."); val startTime = getLogTime
    
    // var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    try {
      if (filterEnty != None) {

        log.debug("Start getMDArticleList ...Call")
        var mdResult = getMDArticleList()
        log.debug("End getMDArticleList ...Call")
        
        dcMD = RootApp.proxyMD.getDCInfoMap()
        
        /** Filtered artikels based on the  supplier Number*/
        if (mdResult.size > 0) mdResult = applySupplierFilter(mdResult, filterEnty.get.supNo.toInt, con)

        if (mdResult.size > 0)   mdRushArts = transformFromMDToEntyList(mdResult)
        log.debug( " getArticles4Rush ()=> RushArts size:"+mdRushArts.size)
        
        /*already distributed articles for RUSH  which are in NEW status  */
        rushArts = getXDockArticles()
        log.debug( " rushArts1:"+rushArts.size)
        
        /*set the Supplier name for the article      */
        log.debug("Start setSupplierName ...Call=>")
        if (rushArts.size > 0) rushArts = setSupplierName(rushArts, con)
        log.debug("After setSupplierName ...Call=>")
        
        /* If an avg and ordNr cointiants in both list then consider only the article from disrtibuted list*/
        val existNewLi = rushArts.map(ele => (ele.avg)).toList
        rushArts.++=(mdRushArts.filter(ele => !(existNewLi.contains(ele.avg))))
        log.debug( " rushArts2:"+rushArts.size)

        /*set the additional  article information */
        if (rushArts.size > 0) setArticleInfo(rushArts, con)
        
     
        /*set the additional  article information */
        if (rushArts.size > 0) buildArtDcStRelation(rushArts,con)
        
       /* set the DC Entites to the article ufm 117 changes */
        
        if (rushArts.size > 0) buildDcentitesForArticle(rushArts,dcMD,con)
 
        /*apply filter for sgNr,artDesc,subSysNr */
     if (rushArts.size > 0) rushArts = applyArtFilter(rushArts)

        /*set the moq and factor for the article and DC combination		 	 */
        log.debug("Start setDCMOQAndFactor ...Call=>")
        if (rushArts.size > 0) setDCMOQAndFactorRush(rushArts, con)
        log.debug("After setDCMOQAndFactor ...Call=>")
                
        /*set the moq and factor for the article and supplier combination		 	 */
        log.debug("Start setSuppMOQAndFactor ...Call=>")
        if (rushArts.size > 0) setSuppMOQAndFactor(rushArts, con)
        log.debug("After setSuppMOQAndFactor ...Call=>")
        
        /*set packing type information details*/
         log.debug("Start setpackingType ...Call=>")
        if (rushArts.size > 0) setVAInfo(rushArts, con)
        log.debug("After setpackingType ...Call=>")
        

        /* setting the BUBP price for the order entity  */
        log.debug("Start setBUBP ...Call=>")
        if (rushArts.size > 0) setBUBP(rushArts, con)
        log.debug("End setBUBP ...  Call=>")

        /* set split information at store level and article level 	 */
        /*log.debug("Start setIsSplitAllowedAndMaxSplitInfo ...Call=>")

        if (rushArts.size > 0) setIsSplitAllowedAndMaxSplitInfo(rushArts, con)
        log.debug("End setIsSplitAllowedAndMaxSplitInfo ...  Call=>")*/
        
        if(rushArts.size>0)rushArts=rushArts.map{
          ele=>{
            ele.orgUfmOrdPrice_=(ele.mmsBubp)
              ele
            }
        }
        if(rushArts.size>0)rushArts=setIBC_KZ(rushArts,con)
        
          if (rushArts.size > 0 && filterEnty.isDefined && filterEnty.get.getDistributionKey && filterEnty.get.isNewDist) 
            setStoreShareValue(rushArts, filterEnty.get.puar)
        
        /* set store  stock information 
        log.debug("Start setOpenStoreStock ...Call=>")
        if (rushArts.size > 0) setOpenStoreStock(rushArts, con)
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
      log.info(s"${RootAppConstants.TRANS_END} OMXD getArticles4Rush process ended."+ getLogDuration(startTime))

    } //end of try	  
    rushArts
  } // end of getArticles4Rush  

  /*get article list from In memory */
  def getMDArticleList() = {
    /** Get the In Memory Article Information */
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    try {
      filterEnty match {
        case Some(filter) => {
			    log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD getMDArticleList Get the In Memory Article process started.")
          mdArtList = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(filterEnty.get.getDelDate).values.toList).filter(_.eksg == filter.puar)

          if (filter.getAssortmentID != 0l) {
            mdArtList = mdArtList.filter(_.projId == filter.getAssortmentID)
          }
		      log.info(s"${RootAppConstants.TRANS_END} OMXD getMDArticleList Get the In Memory Article process ended.")
        }
        case None => /* Nothing to do*/
      }// end of match 
      
    } catch {
      case e: Exception => {
        log.debug(" In Memory Article  Failed:" + e)
        throw new Exception("  In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArtList.size)

    mdArtList
  } //end of getMDArticleList  

  /*transform from "in memory "  article list to OMXDArticleEntity list */
  def transformFromMDToEntyList(artResult: ListBuffer[ArticleInfoEntity]) = {
    var result = ListBuffer[OMXDArticleEntity]()
    var suppName = ""
    if(filterEnty.get.supName != null && !filterEnty.get.supName.equals("")) {
    	suppName  =filterEnty.get.supName 
    } else {
      /*get the supplier name by providing suppNo*/
      suppName = utilGlue.get.getSuppName(filterEnty.get.supNo.toInt)
    }
    
    log.debug("  filterEnty.get.supName: "+ filterEnty.get.supName)
    /**convert the Article info to OMXDArticleEntity entity*/
    if (artResult.size > 0) result = artResult.map(ele => OMXDArticleEntity(ele.sgNr, ele.artno, ele.varno, ele.gbno, 0f, 0l, 1f, false, 1f, false, "", "", filterEnty.get.delDayFrom, filterEnty.get.ordDay, filterEnty.get.delDayFrom, filterEnty.get.ordDay, filterEnty.get.supNo.toInt, suppName, ele.projektartikelId, -1, 0f))
    result
  } //end of transformFromMDToEntyList

  /* get the articles which are orderable  for the given supplier */
  def applySupplierFilter(artLi: ListBuffer[ArticleInfoEntity], suppNo: Int, con: Connection): ListBuffer[ArticleInfoEntity] = {
    var result = ListBuffer[ArticleInfoEntity]()

    var prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    var prstTempIns: PreparedStatement = null
    var prst: PreparedStatement = null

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
      
      prst.setDate(1, DateUtil.toSqlDate(filterEnty.get.delDayFrom))
      prst.setInt(2, suppNo)
      prst.setDate(3, DateUtil.toSqlDate(filterEnty.get.delDayFrom))
      
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {

        var artNr = rs.getInt("artNr")
        var varNr = rs.getInt("varNr")
        var gebiNr = rs.getInt("gebiNr")
        result.appendAll(artLi.filter(_.avg == ArtVarGeb(artNr, varNr, gebiNr)))

      } //end of while

      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:" ,sqlE)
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
    } //end of try

    result
  } //end of applySupplierFilter  
  


  /*get the article based on the given tid ,tid_lief and projArtId for refresh the article in store panel*/
  def getExistsArticle(artEnty: OMXDArticleEntity,fetchFromNew:Boolean= false): ListBuffer[OMXDArticleEntity] = {
    val con = RootApp.datasource.getConnection()
    utilGlue = Some(new OMUtilGlue())
    var lbExpDistArt = new ListBuffer[OMXDArticleEntity]
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    var dcMD = new scala.collection.immutable.HashMap[Int, DCInfoEntity]
    var qry4Execution ="" 
    var whereClause=""
    try {
      con.setAutoCommit(false)
      if (filterEnty != None) {
        /* Get the In Memory Article Information */
        try {
          articleMD = RootApp.proxyMD.getArticleInfoMap()
           dcMD = RootApp.proxyMD.getDCInfoMap()
        } catch {
          case e: Exception => {
            throw new Exception("  In memory data not loaded.Please contact Administrator...")
          }
        }
     if (paxdSupList.contains(artEnty.suppNo))
     {
        whereClause = " and TRUNC(dist.BESTELL_DAT) = \'" + DateUtil.getQueryDate(artEnty.distOrdDay) + "\'"  + " and zbv.projektartikel_xd_id = " + artEnty.projArtId  
     }
     else
     {
       whereClause = " and TRUNC(dist.BESTELL_DAT) = \'" + DateUtil.getQueryDate(artEnty.distOrdDay) + "\'" + " and zbv.tid_lief in( " + artEnty.dcEntities.map(_._tid).mkString(",")+")" + " and zbv.projektartikel_xd_id = " + artEnty.projArtId  

     }
        qry4Execution = qry4XDockArticless + filterEnty.get.getOMXDockWhereClause(false)  + whereClause
        log.debug(" getExistsArticle() qry4Execution:=>" + qry4Execution)
	    /*get all the flat order entities */
	    var flatLb = _load(qry4Execution, Nil)
	    
	     if (filterEnty.get.assortment != null && !filterEnty.get.assortment.equals("")) {
	    	 flatLb = flatLb.filter(eleArt => eleArt.projId == filterEnty.get.getAssortmentID )
	     }
        
	    /*prepare article and its store list */
       
	    lbExpDistArt = ListBuffer().++=:(flatLb.groupBy(omArtFunc).map(ele => omArtWithStFunc(ele._1, ele._2)).toList)
	    
        /*set the additional  article information */
        if (lbExpDistArt.size > 0) setArticleInfo(lbExpDistArt, con)
	    
         /*set the Supplier name for the article 	 	 */
        log.debug("Start setSupplierName ...Call=>")
        if (lbExpDistArt.size > 0) lbExpDistArt = setSupplierName(lbExpDistArt, con)
        log.debug("After setSupplierName ...Call=>")
	    
        

        /*store relation building */
        filterEnty.get.isRushType match {
          case true => if (lbExpDistArt.size > 0) buildArtDcStRelation(lbExpDistArt,con)
          /*In case of BBXD process set the store information for the already existing store from the DB */
          case _ => if (filterEnty.get.isBbxdType) if (lbExpDistArt.size > 0)   setStInfo(lbExpDistArt,con)
        } // end of match 
	    
	       if (lbExpDistArt.size > 0) buildDcentitesForArticle(lbExpDistArt,dcMD,con)   
         if (lbExpDistArt.size > 0) setDCMOQAndFactorRush(lbExpDistArt, con) 
	    
	    /*apply filter for sgNr,artDesc,subSysNr */
        if (lbExpDistArt.size > 0) lbExpDistArt = applyArtFilter(lbExpDistArt)
        
        

        /*set the moq and factor for the article and DC combination		 	 */
        lbExpDistArt.foreach(ele => {
          ele.mmsBubp_=(artEnty.mmsBubp)
          ele.dcMoq_=(artEnty.dcMoq); ele.dcOrdFactor_=(artEnty.dcOrdFactor)
          ele.suppMoq_=(artEnty.suppMoq); ele.suppOrdFactor_=(artEnty.suppOrdFactor);ele.merchGrp_=(artEnty.merchGrp)
        })
         
        /* set information at store level */
        (lbExpDistArt.headOption) match {
          case Some(art) => art.stores.foreach(st => st.setRequiredValues(artEnty.stores.filter(_.hier_lfd == st.hier_lfd)))
          case _ => /* Nothing to do*/ 
        } 
        
        
        ArticleAdditionalInfoUtil.setOMArtAddlInfo(lbExpDistArt,con)  
        
         if (lbExpDistArt.size > 0 && filterEnty.isDefined && filterEnty.get.getDistributionKey && filterEnty.get.isNewDist) 
           setStoreShareValue(lbExpDistArt, filterEnty.get.puar)
           
           
        
       // debugInfo(lbExpDistArt)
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
      //utilGlue.get.closeStatements; 
      utilGlue = None
      if (con != null) con.close()
    } //end of try	  
    lbExpDistArt
  } // end of getExistsArticle  
  
  
  
  
   /*get the article based on the given tid ,tid_lief and projArtId for refresh the article in store panel*/
  def getExistsArticleForRush(artEnty: OMXDArticleEntity,fetchFromNew:Boolean= false): ListBuffer[OMXDArticleEntity] = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD getExistsArticleForRush process started.")
    val con = RootApp.datasource.getConnection()
    utilGlue = Some(new OMUtilGlue())
    var lbExpDistArt = new ListBuffer[OMXDArticleEntity]
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    var dcMD = new scala.collection.immutable.HashMap[Int, DCInfoEntity]
    var qry4Execution ="" 
    var whereClause=""
    try {
      con.setAutoCommit(false)
      if (filterEnty != None) {
        /* Get the In Memory Article Information */
        try {
          articleMD = RootApp.proxyMD.getArticleInfoMap()
          dcMD = RootApp.proxyMD.getDCInfoMap()
        } catch {
          case e: Exception => {
            throw new Exception("  In memory data not loaded.Please contact Administrator...")
          }
        }
        
        whereClause = " and TRUNC(dist.BESTELL_DAT) = \'" + DateUtil.getQueryDate(artEnty.distOrdDay) + "\'"  + " and zbv.projektartikel_xd_id = " + artEnty.projArtId  
        
        
        qry4Execution = qry4XDockArticless + filterEnty.get.getOMXDockWhereClause(false)  + whereClause 
        log.debug(" getExistsArticle() qry4Execution:=>" + qry4Execution)
      /*get all the flat order entities */
      var flatLb = _load(qry4Execution, Nil)
      
       if (filterEnty.get.assortment != null && !filterEnty.get.assortment.equals("")) {
         flatLb = flatLb.filter(eleArt => eleArt.projId == filterEnty.get.getAssortmentID )
       }
        
      /*prepare article and its store list */
       
      lbExpDistArt = ListBuffer().++=:(flatLb.groupBy(omArtFunc).map(ele => omArtWithStFunc(ele._1, ele._2)).toList)
      
        /*set the additional  article information */
        if (lbExpDistArt.size > 0) setArticleInfo(lbExpDistArt, con)
      
         /*set the Supplier name for the article     */
        log.debug("Start setSupplierName ...Call=>")
        if (lbExpDistArt.size > 0) lbExpDistArt = setSupplierName(lbExpDistArt, con)
        log.debug("After setSupplierName ...Call=>")
      
        /*apply filter for sgNr,artDesc,subSysNr */
        if (lbExpDistArt.size > 0) lbExpDistArt = applyArtFilter(lbExpDistArt)

        /*store relation building */
        filterEnty.get.isNewDist match {
          case true => if (lbExpDistArt.size > 0) buildArtDcStRelation(lbExpDistArt,con)
          /*In case of BBXD process set the store information for the already existing store from the DB */
          case _ => if (filterEnty.get.isBbxdType) if (lbExpDistArt.size > 0)   setStInfo(lbExpDistArt,con)
        } // end of match 
        
        

        /*set the moq and factor for the article and DC combination      */
        lbExpDistArt.foreach(ele => {
          ele.mmsBubp_=(artEnty.mmsBubp)
          
          ele.suppMoq_=(artEnty.suppMoq); ele.suppOrdFactor_=(artEnty.suppOrdFactor);ele.merchGrp_=(artEnty.merchGrp)
        })
         
        /* set information at store level */
        (lbExpDistArt.headOption) match {
          case Some(art) => art.stores.foreach(st => st.setRequiredValues(artEnty.stores.filter(_.hier_lfd == st.hier_lfd)))
          case _ => /* Nothing to do*/ 
        } 
        
        
        ArticleAdditionalInfoUtil.setOMArtAddlInfo(lbExpDistArt,con)  
        
          
         if (lbExpDistArt.size > 0) buildDcentitesForArticle(lbExpDistArt,dcMD,con)  
         
         if (lbExpDistArt.size > 0) setDCMOQAndFactorRush(lbExpDistArt, con)
         
          if (lbExpDistArt.size > 0 && filterEnty.isDefined && filterEnty.get.getDistributionKey && filterEnty.get.isNewDist) 
           setStoreShareValue(lbExpDistArt, filterEnty.get.puar)
         
         
         /*set packing type information details*/
         log.debug("Start setpackingType ...Call=>")
        if (lbExpDistArt.size > 0) setVAInfo(lbExpDistArt, con)
        log.debug("After setpackingType ...Call=>")
           
        
       // debugInfo(lbExpDistArt)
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
	  log.info(s"${RootAppConstants.TRANS_END} OMXD getExistsArticleForRush process ended.")
      //utilGlue.get.closeStatements; 
      utilGlue = None
      if (con != null) con.close()
    } //end of try    
    lbExpDistArt
  } // end of getExistsArticle 

  /* preparing Dc entities for the article */
  def buildDcentitesForArticle(artLi: ListBuffer[OMXDArticleEntity], dcMD: scala.collection.immutable.HashMap[Int, DCInfoEntity], con: Connection, isAddArt: Boolean = false) = {
  if(filterEnty != None && filterEnty.get.isRushUpd && !isAddArt){
    artLi.foreach(artEle => {
      val dcStoreList = artEle.stores.filter(_.ordNo > 0).groupBy { str => (str.dc, str.ordNo) }
      dcStoreList.foreach(dcEle => {
        var tid = -1L
        var ordNum = 0L
        var ordStatus = ""; var distOrdStatus = ""
        var ordFlag=0
        var dcMDEnty = dcMD.get(dcEle._1._1).get
        dcEle._2.filter(_.ordNo > 0).groupBy(_.ordNo)
        if (dcEle._2.filter(ele => ele.tid_lief > 0 && ele.ordNo != 0).size > 0) {
          val strEnty = dcEle._2.filter(ele => ele.tid_lief > 0 && ele.ordNo != 0).head
          tid = strEnty.tid_lief
          ordNum = strEnty.ordNo
          ordStatus = strEnty.ordStatus
          distOrdStatus = strEnty.distOrdStatus
          ordFlag=strEnty.ordFlagWWS
        }
        val dcEntity = new OMXDDCEntity(dcEle._1._1, dcMDEnty.dcName, 0f, false, 0f, 0f, 0f, 0f, "", tid, ordNum)
        dcEntity.ordStatus = ordStatus
        dcEntity.distOrdStatus = distOrdStatus
        dcEntity.ordFlagWWS = ordFlag
        dcEntity.setSupplierNo_=(artEle.suppNo)
        dcEntity.setDistDelDate_=(artEle.distDelDay)
        val hier_lfdList = dcEle._2.groupBy(_.hier_lfd)
        val result = new ListBuffer[OMXDStoreEntity]()
        getStores(artEle, dcEle._1._1, con).foreach(ele => {
          hier_lfdList.contains(ele.hier_lfd) match {
            case true  =>
            case false => result += (ele)
          }
        })
        dcEntity.stEntities.clear()
        dcEntity.stEntities.++=(dcEle._2 ++ result).distinct
        dcEntity.assQty_=(dcEle._2.foldLeft(0f)(_ + _.distQty1))
        (filterEnty.get.isNewDist) match {
          case true  => artEle.dcEntities.+=(dcEntity)
            case false => if (dcEntity.distOrderNo > 0) {
             // artEle.is1StAddArtcile = true
              artEle.dcEntities.+=(dcEntity)
            }
          else if (isAddArt) artEle.dcEntities.+=(dcEntity)
        }
        //artEle.dcEntities.+=(dcEntity)
        artEle.dcEntities.sortWith((a, b) => (a._dcno < b._dcno))
      })
    })
  }
  else{
      artLi.foreach(artEle => {
        val dcStoreList = artEle.stores.groupBy { str => (str.dc) }
        dcStoreList.foreach(dcEle => {
          var tid = -1L
          var ordNum = 0L
          var ordStatus = ""; var distOrdStatus = ""
          var ordFlag=0
          var dcMDEnty = dcMD.get(dcEle._1).get
          if (dcEle._2.filter(ele => ele.tid_lief > 0 && ele.ordNo != 0).size > 0) {
            val strEnty = dcEle._2.filter(ele => ele.tid_lief > 0 && ele.ordNo != 0).head
            tid = strEnty.tid_lief
            ordNum = strEnty.ordNo
            ordStatus = strEnty.ordStatus
            distOrdStatus = strEnty.distOrdStatus
            ordFlag=strEnty.ordFlagWWS
          }
          val dcEntity = new OMXDDCEntity(dcEle._1, dcMDEnty.dcName, 0f, false, 0f, 0f, 0f, 0f, "", tid, ordNum)
          dcEntity.ordStatus = ordStatus
          dcEntity.distOrdStatus = distOrdStatus
          dcEntity.setSupplierNo_=(artEle.suppNo)
          dcEntity.setDistDelDate_=(artEle.distDelDay)
          dcEntity.ordFlagWWS = ordFlag
          dcEntity.stEntities.++=(dcEle._2)
          dcEntity.assQty_=(dcEle._2.foldLeft(0f)(_ + _.distQty1))
          (filterEnty.get.isNewDist) match {
            case true  => artEle.dcEntities.+=(dcEntity)
            case false => if (dcEntity.distOrderNo > 0) artEle.dcEntities.+=(dcEntity) else if (isAddArt) artEle.dcEntities.+=(dcEntity)
          }
          //artEle.dcEntities.+=(dcEntity)
          artEle.dcEntities.sortWith((a, b) => (a._dcno < b._dcno))

        })

      })

  }
    
  }

  def getStores(artEle: OMXDArticleEntity, dcNo: Int, con: Connection): ListBuffer[OMXDStoreEntity] = {
    var storeInfoGlue: StoreInfoGlue = new StoreInfoGlue()
    val storeMD = storeInfoGlue.getAllStoresInfoMap(filterEnty.get.delDayFrom)
    var artDcStInfoMap = List[ArtDCStoreTreeEntity]()
    var mdResult = List[ArtDCStoreTreeEntity]()
    artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap_allStores(filterEnty.get.delDayFrom)
    mdResult = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2))
    val dcs = filterEnty.get.dcNo.trim().split("[ ,;]+").toList.map { dc => dc.toInt }
    var lbSt = new ListBuffer[OMXDStoreEntity]
    /*get the list of article/dc/store relation for the each matching distributed article */
    var liSt4ArtDc = mdResult.filter(ele => ele.avg == artEle.avg && dcs.filter(dc => (dc == ele.dcId)).length > 0 &&
      ele.projId == artEle.projId)

    liSt4ArtDc.foreach(mdStEle => {
      /*setting store name and store id */
      var stName = ""
      var stNr = 0
      var bc = 0
      storeMD.contains(mdStEle.hierLfd) match {
        case true => {
          stName = storeMD.get(mdStEle.hierLfd).get.stName
          stNr = storeMD.get(mdStEle.hierLfd).get.stNr
          bc = mdStEle.bkCode
        }
        case false => {
          log.info("The store hierlfd " + mdStEle.hierLfd + " related record is not available in the StoreMD ")
          val storeInfo = getStoreIDByHierlfd(mdStEle.hierLfd, con)
          if (storeInfo._1 != 0) { stNr = storeInfo._1; stName = storeInfo._2 }

        }
      }
      val lbMatchedSt = artEle.stores.groupBy (_.dc).get(dcNo).get.filter(_.hier_lfd == mdStEle.hierLfd)
      lbMatchedSt.foreach(ele => {
      val storeEnty = OMXDStoreEntity(stNr, stName, 0l, true, 0f, 0f, 0f, 0f, 0f, "", mdStEle.hierLfd, -1, -1, 0l, mdStEle.dcId, bc)
	     storeEnty.distFlagWWS=ele.distFlagWWS
	     storeEnty.ordFlagWWS=ele.ordFlagWWS
      if (lbSt.filter(ele => ele.hier_lfd == mdStEle.hierLfd).isEmpty) lbSt.append(storeEnty)
      })
    })
    lbSt
  }
 
  /*  preparing the store list from artilce ,DC and store relation and assigning to article*/
  def buildArtDcStRelation(artLi: ListBuffer[OMXDArticleEntity], con: Connection): ListBuffer[ArtVarGeb] = {
    val missingArt = new ListBuffer[ArtVarGeb]()
    val result = new ListBuffer[OMXDStoreEntity]()
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD buildArtDcStRelation process  started."); val startTime = getLogTime
    
    try {
      /*get all the store which are in island */
      val lbStCatagory = utilGlue.get.getIslandStores(con)

    /*  get store info */
    //val storeMD = RootApp.proxyMD.getStoreInfoMap()
    def getBcCodeValue(filterEnty:OMFilterEntity,ele: ArtDCStoreTreeEntity):Boolean={
    
    if(filterEnty.prmBC!=""){
      ele.bkCode==filterEnty.prmBC.toInt
    }
    else{
      ele.bkCode<=2
    }    
   } 

    var storeInfoGlue: StoreInfoGlue = new StoreInfoGlue()
    val storeMD = storeInfoGlue.getAllStoresInfoMap(filterEnty.get.delDayFrom)

      var  artDcStInfoMap = List[ArtDCStoreTreeEntity]()
      var  mdResult=List[ArtDCStoreTreeEntity]()
   
      if(filterEnty.get.isNewDist)
      {
         artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filterEnty.get.delDayFrom)
         mdResult = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && getBcCodeValue(filterEnty.get,ele) ))
      }
      else
      {
        artDcStInfoMap =RootApp.proxyMD.getArtDCStoreInfoMap_allStores(filterEnty.get.delDayFrom) 
        mdResult = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2 ))
      
      }  

    val dcs = filterEnty.get.dcNo.trim().split("[ ,;]+").toList.map{dc=>dc.toInt}
    artLi.foreach(artEle => {
      
       var lbSt = new ListBuffer[OMXDStoreEntity]
      /*get the list of article/dc/store relation for the each matching distributed article */       
      var liSt4ArtDc = mdResult.filter(ele => ele.avg == artEle.avg && dcs.filter(dc=>(dc==ele.dcId)).length>0 && 
          ele.projId == artEle.projId )
      
     /* Restricting the stores for the rush orders if the supllier is paxd and is not new distribution*/
      if( paxdSupList.contains(artEle.suppNo)&& !(filterEnty.get.isNewDist))  {
      val storeid=getStorehier_lfd(artEle, con)
      liSt4ArtDc = liSt4ArtDc.filter(_.hierLfd==storeid)
      if(liSt4ArtDc!=null && liSt4ArtDc.length>1)
      liSt4ArtDc=  liSt4ArtDc.take(1)
      }
          
      /*loop each store from im-memory and attach to the main article list*/
      liSt4ArtDc.foreach(mdStEle => {
          /*setting store name and store id */
          var stName = ""
          var stNr = 0
          var bc=0
          storeMD.contains(mdStEle.hierLfd) match {
            case true => {
              stName = storeMD.get(mdStEle.hierLfd).get.stName
              stNr = storeMD.get(mdStEle.hierLfd).get.stNr
              bc=mdStEle.bkCode            
            }
            case false => {
              log.info("The store hierlfd "+mdStEle.hierLfd+" related record is not available in the StoreMD ")
              val storeInfo = getStoreIDByHierlfd(mdStEle.hierLfd, con)
              if (storeInfo._1 != 0) { stNr = storeInfo._1; stName = storeInfo._2 }

            }
          }
          if (filterEnty.get.isRushUpd) {
            val lbMatchedSt = artEle.stores.filter(_.hier_lfd == mdStEle.hierLfd)
            if (!lbMatchedSt.isEmpty) {
              lbMatchedSt.foreach(ele => {
                val stEle = ele
                if (filterEnty.get.selStIdLi.contains(stNr.toString())) { // respect the filter  store selection 
                  // prepare from the  in memory data 
                  val storeEnty = OMXDStoreEntity(stNr, stName, stEle.salesOrdNo, true, stEle.orgDistQty, stEle.distQty1, stEle.distQty2,
                    stEle.distQty3, stEle.distQty4, stEle.distUpdStatus, mdStEle.hierLfd, stEle.tid, stEle.tid_lief, stEle.ordNo, mdStEle.dcId,
                    bc, stEle.ordStatus, stEle.distOrdStatus)
					          storeEnty.distFlagWWS=stEle.distFlagWWS
					          storeEnty.ordFlagWWS=stEle.ordFlagWWS
                  if (lbSt.filter(ele => ele.hier_lfd == mdStEle.hierLfd && ele.ordNo == storeEnty.ordNo).isEmpty) lbSt.append(storeEnty)
                }
              })
            } else {
              val storeEnty = OMXDStoreEntity(stNr, stName, 0l, true, 0f, 0f, 0f, 0f, 0f, "", mdStEle.hierLfd, -1, -1, 0l, mdStEle.dcId, bc)
              if (lbSt.filter(ele => ele.hier_lfd == mdStEle.hierLfd && ele.ordNo == storeEnty.ordNo).isEmpty) lbSt.append(storeEnty)
            }

          } else {
            val lbMatchedSt = artEle.stores.filter(_.hier_lfd == mdStEle.hierLfd)
            if (filterEnty.get.selStIdLi.contains(stNr.toString())) { // respect the filter  store selection 
              // prepare from the  in memory data 
              val storeEnty = (!filterEnty.get.isStocType && !filterEnty.get.isStocDistType && filterEnty.get.ordType != "STOC") match {
                case true => OMXDStoreEntity(stNr, stName, 0l, true, 0f, 0f, 0f, 0f, 0f, "", mdStEle.hierLfd, -1, -1, 0l, mdStEle.dcId, bc)
                case _    => OMXDStoreEntity(stNr, stName, 0l, true, 0f, 0f, 0f, 0f, 0f, "", mdStEle.hierLfd, -1, -1, 0l, -1, bc)
              }

              if (!lbMatchedSt.isEmpty) {
                val stEle = lbMatchedSt.head
                storeEnty.distQty1_=(stEle.distQty1); storeEnty.distQty2_=(stEle.distQty2)
                storeEnty.distQty3_=(stEle.distQty3); storeEnty.distQty4_=(stEle.distQty4)
                storeEnty.tid_=(stEle.tid); storeEnty.tid_lief_=(stEle.tid_lief)

                storeEnty.orgDistQty_=(stEle.orgDistQty); storeEnty.salesOrdNo_=(stEle.salesOrdNo)
                storeEnty.distUpdStatus_=(stEle.distUpdStatus)
                /* For Rush New case... we need orderno, order status and dist order status as we are not included them in article entity because of multiple Dcs*/
                // if (filterEnty.get.isNewDist) {
                storeEnty.ordNo = stEle.ordNo
                storeEnty.ordStatus = (stEle.ordStatus)
                storeEnty.distOrdStatus = (stEle.distOrdStatus)
                storeEnty.distFlagWWS=stEle.distFlagWWS
                storeEnty.ordFlagWWS=stEle.ordFlagWWS
                // }
              }
              if (lbSt.filter(ele => ele.hier_lfd == mdStEle.hierLfd).isEmpty) lbSt.append(storeEnty)
            }

          }
           // end of contains check 
       // else{ }
      }) // end of liSt4ArtDc.foreach
      
      /*if no store exist for an article remove the article from article list */
      if (lbSt.isEmpty) {
        artLi.-=(artEle)
        missingArt.append(artEle.avg) 
      } else {
        val divQty = artEle.stores.filterNot(ele => lbSt.map(_.hier_lfd).contains(ele.hier_lfd)).foldLeft(0f)(_+_.orgDistQty)
        artEle.stores.clear();
        artEle.stores.appendAll(lbSt.sortBy(ele => ele.sid))
        artEle.stores.foreach(_.divQty_=(divQty))
        artEle.artBlockingCode= if ( artEle.stores.filter(_.BC <2  ).isEmpty ) "2"  else null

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
      log.info(s"${RootAppConstants.TRANS_END} OMXD buildArtDcStRelation process ended."+ getLogDuration(startTime))

    } //end of try      
    missingArt
  } // end of buildArtDcStRelation 

   
   
  /* set the store information */
  def setStInfo(artLi: ListBuffer[OMXDArticleEntity],con:Connection): Unit = {
    
     /*For BBXD process, adding the new status store to the main article */
     addNewStoreToBBXD(artLi,con)
    
    /*  get store info */
    val storeMD = RootApp.proxyMD.getStoreInfoMap()
    artLi.foreach(artEle => {
      var lbSt = new ListBuffer[OMXDStoreEntity]
      /*get the list of article/dc/store relation for the each matching distributed article */
      val liSt4ArtDc = artEle.stores.toList // artDcStInfoMap.filter(ele => ele.avg == artEle.avg && ele.dcId == filterEnty.get.dcNo.toInt)
      /*loop each store from im-memory and attach to the main article list*/
      liSt4ArtDc.foreach(stEle => {
        /*setting store name and store id */
        var store = storeMD.get(stEle.hier_lfd).getOrElse(null)
        if(store == null) {
          var storeInfoGlue: StoreInfoGlue = new StoreInfoGlue()
          store = storeInfoGlue.getStoreInfoByHierLfd(new Date(), stEle.hier_lfd)
        }
        val stName = store.stName
        val stNr = store.stNr
        if (filterEnty.get.selStIdLi.contains(stNr.toString())) { // respect the filter  store selection
          stEle.storeName_=(stName)
          stEle.sid_=(stNr)
          lbSt.append(stEle)
        } // end of contains check 
      }) // end of liSt4ArtDc.foreach

      /*if no store exist for an article remove the article from article list */
      if (lbSt.isEmpty) artLi.-=(artEle)
      else {
        val divQty = artEle.stores.filterNot(ele => lbSt.map(_.hier_lfd).contains(ele.hier_lfd)).foldLeft(0f)(_ + _.orgDistQty)
        log.debug(" divQty:" + divQty)
        artEle.stores.clear();
        artEle.stores.appendAll(lbSt.sortBy(ele => ele.sid))
        artEle.stores.foreach(_.divQty_=(divQty))
      }
    })

  } // end of setStInfo 
  
  /**
   * In BBXD process , already night run will prepare the store  based on the OS definition.
   * So pick all the stores which are prepared by the night run which are  zb_bkz_verteilung.status_export_mdls in status "NEW"
   * And Build the store entity and append to the article(s) .
   */
  
  def addNewStoreToBBXD(artLi: ListBuffer[OMXDArticleEntity], con: Connection): Unit = {
    var result: Long = 0l
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug(" addStore2BBXD=> " + addNewStoreToBBXD)
      pstmt = con.prepareStatement(addNewStoreToBBXD)

      artLi.foreach(artEle => {
          /* if article is Added newly then no need to build store , it will already build in the before process  */
         val result = artEle._stores.groupBy { eleSt => eleSt.dc } 
         result.foreach(dc => {
	        pstmt.setLong(1, dc._2.head.tid_lief)
	        //pstmt.setDate(2, DateUtil.toSqlDate(distDay))
	        pstmt.setInt(2, artEle.projArtId)
	        val rs = pstmt.executeQuery()
	        while (rs.next()) {
	          val stHiefLfd = rs.getInt("stHiefLfd")
	          val distQty1 = rs.getFloat("akt_menge_1")
	          val distQty2 = rs.getFloat("akt_menge_2")
	          val distQty3 = rs.getFloat("akt_menge_3")
	          val distQty4 = rs.getFloat("akt_menge_4")
	          val orgAssQty = rs.getFloat("orgAssQty")
	
	          val salesOrdNr1 = rs.getLong("salesOrdNr1")
	          val tid = rs.getLong("tid")
	          val tid_lief = rs.getLong("tid_lief")
	
	          val distUpdStatus = rs.getString("distUpdStatus")
	          val dc = rs.getInt("dc")
	          
	          val stEnty = OMXDStoreEntity(0, "", salesOrdNr1, true, orgAssQty, distQty1, distQty2, distQty3, distQty4, distUpdStatus, stHiefLfd, tid, tid_lief)
	          stEnty.dc = dc
	          
	          (artEle.stores.filter(_.hier_lfd == stHiefLfd).isEmpty)   match {
	            case true => artEle.stores.append(stEnty)
	            case _ => /*already store exists */
	          }
	          
	
	        } //end of while
        })  
      })

      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => addNewStoreToBBXD () failed :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  addNewStoreToBBXD ()   failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try    

  }// end of addNewStoreToBBXD 
  
  
  /**
   * set the article information like article desc , sg nr, cbbnr etc..from "In Memory Data"
   */
  def setArticleInfo(artLi: ListBuffer[OMXDArticleEntity],  con: Connection): Unit = {
    var prst: PreparedStatement = null
    var artMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    var projIsSplitAllowedMap = HashMap[Int, Boolean]().empty
    
            /* Get the In Memory Article Information */
        try {
          artMD = RootApp.proxyMD.getArticleInfoMap(filterEnty.get.getDelDate)
      
      /* Get the assortment related, is split allowed value in a map */
      val projects = utilGlue.get.getProjects(filterEnty.get.puar, Some(filterEnty.get.getDelDate))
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
        if (filterEnty != None && filterEnty.get.isNewDist) artEle.projArtId_=(artMD.get(artEle.avg).get.projektartikelId) 
        
        /* Set isSplitAllowed value to an article */
        artEle.isSplitAllowed_=(projIsSplitAllowedMap.get(artEle.projId.toInt).getOrElse(false)) 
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
  def applyArtFilter(lbArtEnt: ListBuffer[OMXDArticleEntity]): ListBuffer[OMXDArticleEntity] = {
    var lbArt = new ListBuffer[OMXDArticleEntity]
    
    lbArt ++= lbArtEnt
    
    
    /* Filtered artikels based on the  ordNr  */
    if (filterEnty.get.ordNos != null && !filterEnty.get.ordNos.equals("")) {
     // if(filterEnty.get.isNewDist){
         lbArt = applyordNrFilterForRushNew(UFMUtils.doSplit(filterEnty.get.ordNos), lbArt) // filter list based on rush new orders
     /* }else{
      lbArt = applyordNrFilter(UFMUtils.doSplit(filterEnty.get.ordNos), lbArt) // pass hmResult as parameter
      }*/
    }      
    
    /* Filtered artikels based on the  artnr  */
    if (filterEnty.get.artNos != null && !filterEnty.get.artNos.equals("")) {
      lbArt = applyArtNrFilter(UFMUtils.doSplit(filterEnty.get.artNos), lbArt) // pass hmResult as parameter
    }    
    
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

    lbArt.distinct

  } //end of applyArtFilter

  /**
   * Get the valid articles based on artikel description, search
   */
  def applyArtDescFilter(artDesc: String, lbArtEnty: ListBuffer[OMXDArticleEntity]): ListBuffer[OMXDArticleEntity] = {
    var lbArt = new ListBuffer[OMXDArticleEntity]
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
  
  
  
  def getArtBsdOnMerchandiseGroupSearch(merGroupId: String, artMD: ListBuffer[OMXDArticleEntity]): ListBuffer[OMXDArticleEntity] ={
     var lbArt = new ListBuffer[OMXDArticleEntity]
    log.debug(" merGroupId:"+merGroupId )
 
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
   * Get the valid articles based on artikel description, search
   */
  def applySuppNameFilter(suppName: String, lbArtEnty: ListBuffer[OMXDArticleEntity]): ListBuffer[OMXDArticleEntity] = {
    var lbArt = new ListBuffer[OMXDArticleEntity]
    /* Apply article description filter, on master list */
    if (suppName != null && suppName.trim() != "") {
      /* Wild card search */
      if (suppName.trim().startsWith("%") && suppName.trim().endsWith("%")) {
        var descCriteria = suppName
        val resDescCriteria = descCriteria.replaceAll("%", "")
        lbArtEnty.foreach(ele => if (ele.suppName.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
          lbArt.append(ele)
        }) // end of art loop           
  
      } else if (suppName.trim().startsWith("%")) {
        var descCriteria = suppName
        val resDescCriteria = descCriteria.replaceAll("%", "")

        lbArtEnty.foreach(ele => if (ele.suppName.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          lbArt.append(ele)
        })

      } else if (suppName.trim().endsWith("%")) {
        var descCriteria = suppName
        val resDescCriteria = descCriteria.replaceAll("%", "")

        lbArtEnty.foreach(ele => if (ele.suppName.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          lbArt.append(ele)
        })

      } else {
        var descCriteria = suppName

        lbArtEnty.foreach(ele => if (ele.suppName.trim.equalsIgnoreCase(descCriteria.trim())) {
          lbArt.append(ele)
        })
      } // end of else 
    } // end of "suppName" null check
    lbArt
  } //end of applyArtDescFilter   
/**Get the valid articles based on ordNo search */
  def applyordNrFilterForRushNew(ordNr: String, liArt: ListBuffer[OMXDArticleEntity]): ListBuffer[OMXDArticleEntity] = {
    var lbArt = new ListBuffer[OMXDArticleEntity]
    if (ordNr != null && ordNr.trim() != "") {
      val arrSg: Array[String] = if (ordNr.contains(',')) ordNr.split(',')
      else Array("")
      if (ordNr.contains(',')) {
        for (x <- arrSg) {
          if (checkIfNumber(x)) {
            liArt.map {abc=> (abc.dcEntities.filter(_.distOrderNo==x.toInt ))}
            val lbSgNr = liArt.filter(!_.dcEntities.filter(_._distOrderNo== x.toInt).isEmpty)
            
            lbArt.appendAll(lbSgNr)

          } // end of number check 
        }
      } else {
        if (checkIfNumber(ordNr)) {
          val lbSgNr = liArt.filter(!_.dcEntities.filter(_._distOrderNo== ordNr.toInt).isEmpty)
          lbArt.appendAll(lbSgNr)
        }
      }
    }
    //log.debug("filtered list size:  "+hmResult.size)
    lbArt

  } //end of applyordNrFilterForRushNew  
  
 /**Get the valid articles based on ordNo search */
  def applyordNrFilter(ordNr: String, liArt: ListBuffer[OMXDArticleEntity]): ListBuffer[OMXDArticleEntity] = {
    var lbArt = new ListBuffer[OMXDArticleEntity]
    if (ordNr != null && ordNr.trim() != "") {
      val arrSg: Array[String] = if (ordNr.contains(',')) ordNr.split(',')
      else Array("")
      if (ordNr.contains(',')) {
        for (x <- arrSg) {
          if (checkIfNumber(x)) {
            val lbSgNr = liArt.filter(_.ordNo == x.toInt)
            lbArt.appendAll(lbSgNr)

          } // end of number check 
        }
      } else {
        if (checkIfNumber(ordNr)) {
          val lbSgNr = liArt.filter(_.ordNo == ordNr.toInt)
          lbArt.appendAll(lbSgNr)
        }
      }
    }
    //log.debug("filtered list size:  "+hmResult.size)
    lbArt

  } //end of applySgNrFilter  
  
 /*Get the valid articles based on artNo search   */
  def applyArtNrFilter(artNr: String, liArt: ListBuffer[OMXDArticleEntity]): ListBuffer[OMXDArticleEntity] = {
    var lbArt = new ListBuffer[OMXDArticleEntity]
    if (artNr != null && artNr.trim() != "") {
      val arrSg: Array[String] = if (artNr.contains(',')) artNr.split(',')
      else Array("")
      if (artNr.contains(',')) {
        for (x <- arrSg) {
          if (checkIfNumber(x)) {
            val lbSgNr = liArt.filter(_.art == x.toInt)
            lbArt.appendAll(lbSgNr)

          } // end of number check 
        }
      } else {
        if (checkIfNumber(artNr)) {
          val lbSgNr = liArt.filter(_.art == artNr.toInt)
          lbArt.appendAll(lbSgNr)
        }
      }
    }
    //log.debug("filtered list size:  "+hmResult.size)
    lbArt

  } //end of applySgNrFilter	  
  
  
  
  /**
   * Get the valid articles based on sgNo search
   */
  def applySgNrFilter(sgNr: String, liArt: ListBuffer[OMXDArticleEntity]): ListBuffer[OMXDArticleEntity] = {
    var lbArt = new ListBuffer[OMXDArticleEntity]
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
  def applySubSysNrFilter(subSysNr: String, lbArtEnty: ListBuffer[OMXDArticleEntity]): ListBuffer[OMXDArticleEntity] = {
    var lbArt = new ListBuffer[OMXDArticleEntity]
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

 

  /* Update MOQ and FACTOR for the DC and article */
  def setDCMOQAndFactor(lbArtEnt: ListBuffer[OMXDArticleEntity], con: Connection): Unit = {
    try {
      lbArtEnt.foreach(eleArt => {
        /*Getting  moq and factor for  the DC and article*/
        val liMoqOrdFact = utilGlue.get.getDCMOQAndFactor (eleArt.avg, filterEnty.get.dcNo.toInt)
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
  
  /* Update MOQ and FACTOR for the DC and article for Rush type */
  def setDCMOQAndFactorRush(lbArtEnt: ListBuffer[OMXDArticleEntity], con: Connection): Unit = {
    try {
      lbArtEnt.foreach(eleArt => {
        eleArt.dcEntities.foreach( dcEnty => {
          /*Getting  moq and factor for  the DC and article*/
        val liMoqOrdFact = utilGlue.get.getDCMOQAndFactor (eleArt.avg, dcEnty.dcno)
        var moq = 1f; var orderFactor = false;
        if(liMoqOrdFact != (0,0) ) moq= liMoqOrdFact._1 ;  orderFactor = (if (liMoqOrdFact._2 == 0f) false else true)
        dcEnty.moqmultipleInt_=(moq)
        dcEnty.orderFactor_=(orderFactor)
          
          
        })
        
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
  } // end of setDCMOQAndFactorRush

  /* set supplier  MOQ and FACTOR for each  article */
  def setSuppMOQAndFactor(artLi: ListBuffer[OMXDArticleEntity], con: Connection) = {
    try {
      artLi.foreach(eleArt => {
        /*Getting  moq and factor for  the DC and article*/
        val moqOrdFact = utilGlue.get.getSuppMOQAndFactor(eleArt.avg, eleArt.suppNo)
        eleArt.suppMoq_=(moqOrdFact._1)
        eleArt.suppOrdFactor_=(moqOrdFact._2)
      }) // end of article
    } catch {
      case sqlE: SQLException => {
        log.error(" setSuppMOQAndFactor()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setSuppMOQAndFactor()  failed:" ,e)
        throw e
      }
    } finally {
    } //end of finally
  } // end of setSuppMOQAndFactor
  
   /*
   * set  va  Info
   */
  def setVAInfo(lbArtEnt: ListBuffer[OMXDArticleEntity], con: Connection) = {

    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(vaQry.toString())
      log.debug(" vaQry.toString():" + vaQry.toString())

      lbArtEnt.foreach(eleArt => {
        val packingType = getVA(eleArt.art, eleArt.gebi, con, pStmt)
        eleArt.pt_=(packingType) // set the VA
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

  /* To set MMS BUBP price  */
  def setBUBP(artLi: ListBuffer[OMXDArticleEntity], con: Connection): Unit = {
    var prstZTAIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    val prstBUBPIns = con.prepareStatement(tempCalcBUBPQuery.toString())
    log.debug(" prstBUBPIns:" + tempCalcBUBPQuery.toString())

    val defBUBPParamStmt = con.prepareStatement(defBUBPParamQuery.toString())
    log.debug(" defBUBPParamStmt:" + defBUBPParamQuery.toString())

    var defBUBParam = 0
    try {

      filterEnty.get.isNewDist match {
          /*In  new  mode article nserted into  GTT ZB_TEMP_ARTVARGEBI in the method  applySupplierFilter() */
        case true => /* Nothing to do*/ 
          
          /*In update  mode article need to insert into  GTT ZB_TEMP_ARTVARGEBI */
        case _  => {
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
        } //end of case true
      } // end of match 

      /* inserting 	data from ma_var_lief_dat to GTT table  "zb_temp_calc_bubp" */
      prstBUBPIns.execute()

      /* Getting the default BUBP parameter */
      val defRs = defBUBPParamStmt.executeQuery()

      while (defRs.next()) {
        defBUBParam = defRs.getInt("bubpDefParam")
      } //end of while

      log.debug("defBUBParam:" + defBUBParam)
      artLi.foreach(eleArt => {
        val defBUBPDate = if (defBUBParam == 1) eleArt.stocDelDay else eleArt.stocOrdDay
        /*Get the bubp price for the given article ,var,suppNr and date */
        val bewBubpPrice = utilGlue.get.getBUBPPrice(eleArt.avg, eleArt.suppNo, eleArt.stocOrdDay, eleArt.stocDelDay, defBUBPDate,con)
        eleArt.mmsBubp_=(bewBubpPrice)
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

  /* set  the open stock information */
  def setOpenStoreStock(artLi: ListBuffer[OMXDArticleEntity], con: Connection) = {
    var prst: PreparedStatement = null
    try {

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
    } //end of finally
  } // end of setOpenStoreStock      

  
  /* set  the open stock information at artccile level  */
  def setOpenStStock4Article(artEnty: OMXDArticleEntity, filterEnty: Option[OMFilterEntity] = None ):Unit = {
    var prst: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {

      log.debug(" openStockQuery4Article:" + openStockQuery4Article)
      prst = con.prepareStatement(openStockQuery4Article.toString())
      prst.setInt(1, artEnty.art)
      prst.setInt(2, artEnty.variant)
      prst.setInt(3, artEnty.gebi)

      val rs = prst.executeQuery()
      while (rs.next()) {
        val openStock = rs.getFloat("openStock")
        val storeHierLfd = rs.getFloat("storeHierLfd")

        artEnty.stores.foreach(stEle => {
          if (stEle.hier_lfd == storeHierLfd) stEle.storeStock_=(openStock) // assign the open stock
        }) // end of store loop 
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
  def setIsSplitAllowedAndMaxSplitInfo(artLi: ListBuffer[OMXDArticleEntity], con: Connection) = {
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
  
  
  
  def setIBC_KZ(artLi: ListBuffer[OMXDArticleEntity], con:Connection): ListBuffer[OMXDArticleEntity]={  
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var ibc_kz_map = new HashMap[Int, Int]()  
    try {
       val projIds=artLi.map(_.projArtId).mkString(",")
      pstmt = con.prepareStatement("select projektartikel_xd_id ,IBC_KZ from zb_projektartikel_xd  where projektartikel_xd_id in (" + projIds + ")")
       rs = pstmt.executeQuery()
      while (rs.next()) {
        var id = rs.getInt("projektartikel_xd_id")
        var ibc_kz = rs.getInt("IBC_KZ")
        ibc_kz_map += (id -> ibc_kz)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("setIBC_KZ() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("setIBC_KZ() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    }
    ibc_kz_map
    
   artLi.map(ele=> {
      ele.setIBCheck_=(if(ibc_kz_map.get(ele.projArtId).get==1)true else false)
    })
  artLi
  }

  def getRuSuTid(projektXdId: Long) = {
    var result = -1l
    val con = RootApp.datasource.getConnection()
    try {
      result = sdCUDGlue.getExistingTID(RUSU_TYP, filterEnty, projektXdId, -1, -1, filterEnty.get.ordDay, filterEnty.get.delDayFrom, con)
    } catch {
      case e: Exception => {
        log.error("getRuSuTid() operation is failed: for ProjArtID:" + projektXdId + " Error:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try	  

    result
  }
  
  /*To do the data sync operation of a given list of articles */
  def doSync(artLb: ListBuffer[OMXDArticleEntity]): Int = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD doSync process started.")
    var retResult = 0
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false)
      if (filterEnty != None) {
        /** Load Puar id  */
        filterEnty.get.puarId_=(new OMUtilGlue().getEksgId(filterEnty.get.puar))
        
        filterEnty.get.isNewDist match {
          case true => /*nothing to do */
          case _ => {
            /*Delete operation */
            val delLi = artLb.filter(ele => ele.getChangeType == StateChangeType.DELETE)
            /*delete article */
            delLi.foreach(delArt => { sdCUDGlue.doDelete(delArt, filterEnty, con) })
            
            /*delete order */
            delLi.foreach(delArt => { sdCUDGlue.doDelOrd(delArt, filterEnty, con) })
            
            sdCUDGlue.doDelDayUpd(artLb, filterEnty, con)
            
            
          }
        }
        
         
            /*Fresh Dist and ADD ARTICLE  Insert operation */
            val addLi = artLb.filter(ele => ele.getChangeType == StateChangeType.ADD)
            /* to set MRP, VAT & GST for INDIA*/
            //if(!addLi.isEmpty && RootApp.considerMRP) new MRPUtils().setRUSHORDMRPBUBPVATGST4ArtList(addLi, filterEnty.get.supNo.toInt, filterEnty.get.dcNo.toInt, addLi.head.distDelDay, true, con)
           
            addLi.foreach(addArt => { sdCUDGlue.doSave(addArt, filterEnty, con) })   
            
            /*QU_UPD  operation */
            val quUpdLi = artLb.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isOnlyOrdQtyUpdated)
            quUpdLi.foreach(quUpdArt => { sdCUDGlue.doQtyUpd(quUpdArt, filterEnty, con) })

            /*PR_UPD  operation */
            val prUpdLi = artLb.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isOnlyPriceUpdated)
        prUpdLi.foreach(eleArt => eleArt.dcEntities.foreach(eleDC => {
          sdCUDGlue.doPriceUpd(eleArt, eleDC, filterEnty, con, false, eleDC._tid)
        }))
            //prUpdLi.foreach(prUpdArt => { sdCUDGlue.doPriceUpd(prUpdArt, filterEnty, con) })
            
            
             /*PR_QU_UPD  operation */
            val prQtyUpdLi = artLb.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isPrQtyUpdated)
            prQtyUpdLi.foreach(prQtyUpdArt => { sdCUDGlue.doPriceQtyUpd(prQtyUpdArt, filterEnty, con) })            
           
            
            
      } // end of if check 

      /* Commit the total transaction */
      con.commit()
    } catch {
      case e: Exception => {
        retResult = -1
        log.error(" OMXDReadGlue()=>Data sync operation of Article /store  save/update is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
	  log.info(s"${RootAppConstants.TRANS_END} OMXD doSync process ended.")
	  if (con != null) con.close()
    } //end of try
    retResult
  } //end of doSync	 
  
  
  /*To do the data sync operation of a given list of articles .. only for Rush new  */
  def doSyncForRush(artLb: ListBuffer[OMXDArticleEntity]): Int = {
	var retResult = 0
    log.info(s"${RootAppConstants.TRANS_BEGIN} doSyncForRush OM process started.")
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false)
      if (filterEnty != None) {
        /** Load Puar id  */
        filterEnty.get.puarId_=(new OMUtilGlue().getEksgId(filterEnty.get.puar))
        
        filterEnty.get.isNewDist match {
          case true => /*nothing to do */
          case _ => {
            /*Delete operation */
            val delLi = artLb.filter(ele => ele.getChangeType == StateChangeType.DELETE)
            /*delete article */
            delLi.foreach(delArt => {delArt.dcEntities.foreach(dcEnty => { sdCUDGlue.doDelete(delArt, filterEnty, con, dcEnty._tid) })})
            
            /*delete order */
            delLi.foreach(delArt => {delArt.dcEntities.foreach(dcEnty => { sdCUDGlue.doDelOrd(delArt, filterEnty, con, dcEnty._tid) })})
            
            /** this method mainly for BBXD*/
            sdCUDGlue.doDelDayUpd(artLb, filterEnty, con)
            
            
          }
        }
        
         
            /*Fresh Dist and ADD ARTICLE  Insert operation */
            val addLi = artLb.filter(ele => ele.getChangeType == StateChangeType.ADD)
            
            /* ufm 117 changes ... skipped this logic here and implement at doSaveForRush as article MRP Etc are calculated using Dc*/
            /* to set MRP, VAT & GST for INDIA*/
            // if(!addLi.isEmpty && RootApp.considerMRP) new MRPUtils().setRUSHORDMRPBUBPVATGST4ArtList(addLi, filterEnty.get.supNo.toInt, dcs.head.toInt, addLi.head.distDelDay, true, con)
           
            addLi.foreach(addArt => { sdCUDGlue.doSaveForRush(addArt, filterEnty, con) })   
            
            /*QU_UPD  operation */
            val quUpdLi = artLb.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isOnlyOrdQtyUpdated)
            quUpdLi.foreach(quUpdArt => { sdCUDGlue.doQtyUpd(quUpdArt, filterEnty, con) })

            /*PR_UPD  operation */
            val prUpdLi = artLb.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isOnlyPriceUpdated)
            prUpdLi.foreach(prUpdArt =>{prUpdArt.dcEntities.foreach(dcEnty => {  sdCUDGlue.doPriceUpd(prUpdArt, dcEnty, filterEnty, con, false ,dcEnty._tid) })})
            
            
             /*PR_QU_UPD  operation */
            val prQtyUpdLi = artLb.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isPrQtyUpdated)
            prQtyUpdLi.foreach(prQtyUpdArt => { sdCUDGlue.doPriceQtyUpd(prQtyUpdArt, filterEnty, con) })            
           
            
            
      } // end of if check 

      /* Commit the total transaction */
      con.commit()
    } catch {
      case e: Exception => {
        retResult = -1
        log.error(" OMXDReadGlue()=>Data sync operation of Article /store  save/update is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
      log.info(s"${RootAppConstants.TRANS_END} doSyncForRush OM process ended.")
    } //end of try
    retResult
  } //end of doSync  
  
  /*get the NEW and fresh distribution  articles */
  def getSelectedAddArticles( tidProjArtIds:String): ListBuffer[OMXDArticleEntity] = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} getSelectedAddArticles OM process started.")
    var con:Connection = null
    var newDistArts = new ListBuffer[OMXDArticleEntity]
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    try {
       con = RootApp.datasource.getConnection()
      if (filterEnty != None) {

        /* Get the In Memory Article Information */
        try {
          articleMD = RootApp.proxyMD.getArticleInfoMap()
        } catch {
          case e: Exception => {
            throw new Exception("  In memory data not loaded.Please contact Administrator...")
          }
        }

        /*set the additional  article information */
        if (newDistArts.size > 0) setArticleInfo(newDistArts,  con)

        /*apply filter for sgNr,artDesc,subSysNr */
        if (newDistArts.size > 0) newDistArts = applyArtFilter(newDistArts)

        /*set the additional  article information */
        if (newDistArts.size > 0) buildArtDcStRelation(newDistArts,con)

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


        ArticleAdditionalInfoUtil.setOMArtAddlInfo(newDistArts,con)
       // debugInfo(newDistArts)

        /* Commit the total transaction */
        log.info("End getNewDistArticles()")

      } // end of  filterEnty != None
    } catch {
      case e: Exception => {
        log.error(" getFreshArticles() operation is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
        if(con != null) con.close
		log.info(s"${RootAppConstants.TRANS_END} getSelectedAddArticles OM process ended.")
    } //end of try	  
    newDistArts
  } // end of getFreshArticles 
  
  
  
  
  /*logging the info*/
  def debugInfo(lbArtEnt: ListBuffer[OMXDArticleEntity]) = {
    log.debug("==================Start Debug Information=======================================")

    lbArtEnt.foreach(artEle => {
      log.debug(" artNr:" + artEle.art + " varnr:" + artEle.variant + " gebiNr:" + artEle.gebi + " projArtId:" + artEle.projArtId 
    		  	+" mmsBubp:"+artEle.mmsBubp + " moq:"+artEle.dcMoq+" factor:"+artEle.dcOrdFactor 
    		  	+" status:"+artEle.distOrdStatus +" ordNo:"+artEle.ordNo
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
  
  
   /**
   * To get supplier entities from In memory
   */
  def getSupplierList() = {

    var con:Connection = null
    var supList = ListBuffer[SuppResultEntity]()

    log.debug("Start getMDArticleList ...Call in getSupplierList")
    val mdArtList = getMDArticleList()
    log.debug("End getMDArticleList ...Call in getSupplierList")

   var prstIns: PreparedStatement = null
    
    var prstTempIns: PreparedStatement = null
    var prst: PreparedStatement = null

    try {
        con=RootApp.datasource.getConnection()
        con.setAutoCommit(false)
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")   
      /** Inserting filtered articles into temp table and joining with the article supplier master data tables */
      mdArtList.foreach(art => {
        prstIns.setInt(1, art.artno)
        prstIns.setInt(2, art.varno)
        prstIns.setInt(3, art.gbno)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /** Insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.*/
      val tempInsQry = getTempArtVarGebiSuppQuery() + getTempAVGSuppQryWhereClause(filterEnty.get.getSupNo)
      prstTempIns = con.prepareStatement(tempInsQry)
      log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)

      log.debug("Start  tempArtVarGebiSuppQuery...Call=>" + System.currentTimeMillis())
      prstTempIns.execute()
      log.debug("End  tempArtVarGebiSuppQuery...  Call=>" + System.currentTimeMillis())

      /** Prepare the artikel and supplier query by taking the selected input */
      val artSuppQuery = getArtSuppQryHead() +  getArtSuppSerchQry(filterEnty.get.delDayFrom)  

      log.debug("Query for Article  Supplier from master tables Info:" + artSuppQuery)
      val prst = con.prepareStatement(artSuppQuery.toString())

      log.debug("Start  artSuppQuery ...Call=>" + System.currentTimeMillis())
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {
        //Supplier list entities 
        supList += SuppResultEntity(rs.getInt("suppNr"), rs.getString("suppName"))
      } //end of while
      if (rs != null) rs.close()
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:" ,sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("getArtSuppList for a given filter criteria is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (con != null) con.close()
    } //end of try
    supList.toList.distinct
  } //end of getSupplierList

  def getSelAddArticles(artSel: List[ArtResultEntity], masterList: ListBuffer[OMXDArticleEntity], selOrdType: String): (ListBuffer[OMXDArticleEntity], ListBuffer[ArtVarGeb]) = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} getSelAddArticles OMXD process Started.")
    val result: ListBuffer[OMXDArticleEntity] = ListBuffer()
    val missingArt = new ListBuffer[ArtVarGeb]()
    var dcMD = new scala.collection.immutable.HashMap[Int, DCInfoEntity]
    selOrdType match {
     case (RUSH_TYP_UI |BBXD_TYP_UI) => {
        val con = RootApp.datasource.getConnection()
        utilGlue = Some(new OMUtilGlue())
        try {
          con.setAutoCommit(false)
          dcMD = RootApp.proxyMD.getDCInfoMap()
          artSel.foreach(art => {
            breakable {
              masterList.foreach(eleArt => {
                
                eleArt.dcEntities.filter(_.distOrderNo == art.ordNo).headOption match {
                  case Some(eleDC) =>
                    val resEnty = OMXDArticleEntity(art.sg_no, art.art_no, art.varnr, art.gebi_nr, 0f, 0, 1f, true, 1f, true, "", "",
                      eleArt.stocDelDay, eleArt.stocOrdDay, eleArt.distDelDay, eleArt.distOrdDay, eleArt.suppNo, eleArt.suppName, art.projArtId, eleDC._tid, 0f, false)
                    resEnty.is1StAddArtcile_=(true)
                    resEnty.setSelectedDC_=(eleDC.dcno)
                    resEnty.setSelOrdForAddArt_=(art.ordNo)
                    result.append(resEnty)
                    break
                  case None =>
                }
              })
            }
            /*  val masterEntyOpt = masterList.filter(_.ordNo == art.ordNo).headOption
            masterEntyOpt match {
              case Some(me) => {

                val resEnty = OMXDArticleEntity(art.sg_no, art.art_no, art.varnr, art.gebi_nr, 0f, 0, 1f, true, 1f, true, "", "",
                  me.stocDelDay, me.stocOrdDay, me.distDelDay, me.distOrdDay, me.suppNo, me.suppName, art.projArtId, me.tid, 0f, false)
                resEnty.is1StAddArtcile_=(true)
                resEnty.setSelectedDC_=(me.getSelectedDC)
                result.append(resEnty)
              }
              case _ =>  Nothing to do
            } */ //end of match.
          })

          result.nonEmpty match { case true => this.setArticleInfo(result, con); case _ => /* Nothing to do */ }
          // result.nonEmpty match { case true => this.setDCMOQAndFactor(result, con); case _ => /* Nothing to do */ }
          result.nonEmpty match { case true => this.setSuppMOQAndFactor(result, con); case _ => /* Nothing to do */ }
          result.nonEmpty match { case true => this.setBUBP(result, con); case _ => /* Nothing to do */ }
          result.nonEmpty match { case true => this.setIsSplitAllowedAndMaxSplitInfo(result, con); case _ => /* Nothing to do */ }
          result.nonEmpty match { case true => missingArt.appendAll(this.buildArtDcStRelation(result, con)); case _ => /* Nothing to do */ }
          result.nonEmpty match { case true => this.buildDcentitesForArticle(result, dcMD, con, true); case _ => /* Nothing to do */ }
          result.foreach(eleArt => {
            val dcEnty = eleArt.dcEntities.filter(ele => ele.dcno == eleArt.getSelectedDC).head
            dcEnty._tid = eleArt.tid
            eleArt.tid = 0
            eleArt.dcEntities.clear()
            eleArt.dcEntities.append(dcEnty)
          })
          result.nonEmpty match { case true => this.setDCMOQAndFactorRush(result, con); case _ => }
          ArticleAdditionalInfoUtil.setOMArtAddlInfo(result, con)
          con.commit()
        } catch {
          case e: Exception => {
            log.error(" OMXDReadGlue() => getArticles() operation is failed:" ,e)
            con.rollback()
            throw e
          }
        } finally {
          /* do finally operations */
         // utilGlue.get.closeStatements; 
          utilGlue = None
          if (con != null) con.close()
		  log.info(s"${RootAppConstants.TRANS_END} getSelAddArticles OMXD process ended.")
        } //end of try
      }//end of otherthan bbxd check.
       case _ => log.info("selOrdType is not RUSH_TYP_UI and BBXD_TYP_UI ")
         
    }//end of match.

    (result, missingArt)
  }//end of getSelAddArticles
  
  /* Update Supplier Name for articles */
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
    	
       /*Filtered supplier based on the  supplier name*/
        if (lbArtEnt.size > 0 && filterEnty.get.suppName != null && !filterEnty.get.suppName.equals("")) {
          lbArtEntites = applySuppNameFilter(filterEnty.get.suppName, lbArtEntites) // pass hmResult as parameter
        }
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
  
/*To set each store share*/
  def setStoreShareValue(rushArticles: ListBuffer[OMXDArticleEntity], puar: Int) = {
    val shareValuesMap = RootApp.getDistStList(puar)
    val storeKey = (storeEnty: OMXDStoreEntity) => {
      val share = shareValuesMap.getOrElse(storeEnty.hier_lfd, 0f)
      storeEnty.setStoreShare_=(share)
      storeEnty
    }
    rushArticles.foreach(eleArt => {
     eleArt.dcEntities.foreach(ele =>{
      val listOfStores = ele.stEntities.map(storeKey(_)).filter(_.getStoreShare > 0)
      val allStoresShare = listOfStores.foldLeft(0f)(_ + _.getStoreShare)
      listOfStores.foreach(eleSt => {
        val storePercent = UFMUtils.getStoreDistPercentage(eleSt.getStoreShare, allStoresShare)
        eleSt.setStoreDistPercentage_=(storePercent)
      })
      })

    })
  }// end of setStoreShareValue
  

  
  /*========================All Sql Queries ======================================= */

  /* Query to get NEW/EPR/EXP distributions  */
  val qry4XDockArticles = """
						       select 
  zlb.art_nr as artNo, 
  zlb.var as varNo, 
  zlb.gebi_nr as gebiNo, 
  zlb.subsys_art_nr as subSysNo, 
  a.dcMoq, 
  a.dcOrdFactor, 
  zlb.ek_preis_eur as ufmPrice, 
  a.ordNo, 
  a.dcNo, 
  a.ordStatus, 
  a.distOrdStatus, 
  a.distUpdStatus, 
  a.stocOrdDay, 
  a. stocDelDay, 
  a.distDelDay, 
  a.distOrdDay, 
  a. suppNo, 
  a.suppName, 
  a. akt_menge_1, 
  a. akt_menge_2, 
  a. akt_menge_3, 
  a.akt_menge_4, 
  a.projArtId, 
  a.salesOrdNr1, 
  a.stHiefLfd, 
  a.tid, 
  a.tid_lief, 
a.orgAssQty, 
  a. expNr, 
  a.projId, 
 a.ordType, 
  a.oldStocDelDay, 
  (select IBC_KZ from zb_projektartikel_xd pa where pa.projektartikel_xd_id = zlb.projektartikel_xd_id ) as IBC_KZ , 
  a.wws_status_head, 
 a.wws_status_child 
from 
  (select
                                    distinct
                                     zbv.art_nr                 as artNo
                                    ,zbv.var                    as varNo
                                    ,zbv.gebi_nr                as gebiNo
                                    ,zbv.subsys_art_nr          as subSysNo
                                   
                                    ,zbv.miab_menge             as dcMoq
                                    ,zbv.vielfach_kz            as dcOrdFactor                                    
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
                   
                    ,nvl(stoc.bestellung_xd_id,0) as wws_status_head
                ,nvl(zbv.bestellung_xd_id,0) as wws_status_child
                            ,zbv.projektartikel_xd_id
                            from  zb_bestellung stoc
                            ,zb_bestellung dist 
                           
                            ,zb_bkz_verteilung zbv
                         
                         
                            where  1=1 
                             
                            and dist.tid                 = zbv.tid 
                         
                            and stoc.tid                 = zbv.tid_lief               
                                          
    
						"""
		  												    
	val qry4XDockArticlesExtension =	"""
            )a, 
  zb_lief_bestellung zlb 
where 
  1 = 1 
  AND a.projektartikel_xd_id = zlb.projektartikel_xd_id 
  AND a.tid_lief = zlb.tid
            """					
  val qry4XDockArticless = """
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
                    , pa.IBC_KZ as IBC_KZ
                    ,nvl(stoc.bestellung_xd_id,0) as wws_status_head
                ,nvl(zbv.bestellung_xd_id,0) as wws_status_child
                            from  zb_bestellung stoc
                            ,zb_bestellung dist 
                            ,zb_lief_bestellung zlb
                            ,zb_bkz_verteilung zbv
                            ,zb_projektartikel_xd pa
                           -- ,li_lieferant ll 
                            where  1=1 
                              and   pa.projektartikel_xd_id=zlb.projektartikel_xd_id
                            and stoc.tid                 = zlb.tid
                            and dist.tid                 = zbv.tid 
                         --   and stoc.lief_nr             = ll.lief_nr
                            and stoc.tid                 = zbv.tid_lief               
                and zlb.projektartikel_xd_id = zbv.projektartikel_xd_id                           
    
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
    
  def getArtSuppSerchQry(delDayFrom:Date) = {
    var qry = if (filterEnty.get.getSupNo != 0) getArtSuppQryHeadWhereClause(filterEnty.get.getSupNo) else getArtSuppNameQryHeadWhereClause
    qry += " AND ( (\'" + DateUtil.getQueryDate(delDayFrom) + "\')  BETWEEN trunc(liallg.gueltig_ab) AND trunc(liallg.gueltig_bis)) " 
    qry + getArtSuppQryGroupClause
    
  } // end getArtSuppSerchQry 

  def getArtSuppNameQryHeadWhereClause = { " and li.match_name LIKE '" + filterEnty.get.supName.trim() + "'" }
  
  def getArtSuppQryGroupClause = { " GROUP By li.lief_nr ,li.match_name,lief.art_nr ,lief.var ,lief.gebi_nr " }
  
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
  
 def getSuppFilterClauss = """	AND  trunc(?)  BETWEEN trunc(liallg.gueltig_ab) AND trunc(liallg.gueltig_bis)
				    		and to_number(lief.LIEF_NR) = ?
				    		AND  trunc(?)  BETWEEN trunc(sperr.gueltig_ab) AND trunc(sperr.gueltig_bis)
		 				"""
  
def getArtSuppQryHeadWhereClause(suppNo: Int) = { " and to_number(lief.LIEF_NR) in (" + suppNo + ") " }  
    
    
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
    
 /*
  * Query tO get MOQ and FACTOR for the  article and Supplier
  */
  val artSuppMOQFactorQuery = """
			   select   nvl(mhve.miab_menge,1) AS moq
				         ,nvl( mhve.vielf_kz,1)  AS isMultiple 
				 from ma_hier_var_ek_gebi_lief_dt mhve
				where 1               = 1      
	  			  and	trunc(sysdate) between trunc(mhve.gueltig_ab) and  trunc(mhve.gueltig_bis) 
	  			  and 	(   mhve.hier_lfd =0 OR  
	  							mhve.hier_lfd IN (SELECT hier_lfd FROM zb_vl WHERE  kz_aktiv =1  ) 
				      		) 
				  and  art_nr  = ?
				  and  var     = ?
				  and  gebi_nr = ?
				  and  lief_nr =  ?
			"""    
    
    
val addNewStoreToBBXD = """
								  select
								 dist.hier_lfd   as stHiefLfd 
								,akt_menge_1                as akt_menge_1
								,akt_menge_2                as akt_menge_2    
								,akt_menge_3                as akt_menge_3
								,akt_menge_4                as akt_menge_4
  								,( akt_menge_1 +akt_menge_2+akt_menge_3+akt_menge_4)  as orgAssQty
								,zbv.markt_bestell_nr_1     as salesOrdNr1
								,zbv.tid                    as tid
								,zbv.tid_lief               as tid_lief
								,nvl(zbv.status,' ')        as distUpdStatus
								,dist.lager_lief_nr as dc
								 from 
								zb_bestellung dist ,
								zb_bkz_verteilung zbv 
								where 1					 = 1 
								and zbv.tid 			 = dist.tid 
								and zbv.status_export_mdls in ( '"""+STATUS_NEW+"""' ) 
								and zbv.tid_lief 		 = ? 
								and projektartikel_xd_id = ? 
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
								
   val suppNameQry = """ 		
							select  li.match_name as suppName 
							from li_allg liallg , li_lieferant li 
							where 1=1 
							and trunc(sysdate) between trunc(liallg.gueltig_ab) and trunc(liallg.gueltig_bis)
							and li.lief_nr = liallg.lief_nr 
							and li.lief_nr = ?  
								"""
 val StoreQry="""select HIER_LFD from zb_bestellung where bestell_nr= ?"""
 val getStoreIDQry = """select distinct bkz, bname from zb_rt_bkz2_view where hier_lfd = ? and rownum =1"""
}//end of class.