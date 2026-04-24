package net.metrosystems.ufm.ordermaintenance.stocord.entity

import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.math.BigDecimal.double2bigDecimal
import net.metrosystems.base.persistence.DBGlue
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.ufm.common.util.ArticleAdditionalInfoUtil
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.ordermaintenance.entity.OMUtilGlue
import net.metrosystems.ufm.ordermaintenance.entity.SuppResultEntity
import scala.collection.JavaConversions._
import java.sql.CallableStatement
import java.util.Date
import scala.collection.mutable.HashMap
import OMSOReadGlue.log
import net.metrosystems.base.util.UFMLogger

object OMSOReadGlue {
  val log = UFMLogger.namedLog(classOf[OMSOReadGlue].getCanonicalName()) 
}

/**
 * Glue class, for OrderManintenance read operations. 
 */
@serializable
class OMSOReadGlue(filterEnty: Option[OMFilterEntity]) extends DBGlue[OMSOFlatEntity] {
  
  def defaultMapping = (rs: ResultSet) => { 
       var phyQty= rs.getFloat("PhyQty")
	   if(rs.wasNull())  phyQty=  Float.NaN 

	   val omsoFlatEnty= OMSOFlatEntity(
				    rs.getInt("ordNo"),
				    rs.getString("ordType"),
				    rs.getDate("ordDay"),
				    rs.getDate("delDay"),
				    rs.getInt("suppNo"),
				    rs.getString("suppName"),
				    rs.getInt("dcNo"),
				    rs.getLong("projId"),
				    rs.getInt("ord_tid"),
				    rs.getInt("artNo"),
				    rs.getInt("varNo"),
				    rs.getInt("gebiNr"),
				    rs.getInt("subSysNo"),
				    phyQty, 
				    rs.getFloat("ordQty"),
				    rs.getFloat("distQty"),
				    rs.getFloat("price"),
				    rs.getInt("projArtId"),
				    rs.getString("articleStatus"),
				    rs.getString("ordStatus"),
				    rs.getFloat("ordQty"),
				    rs.getFloat("price")
				  
				   
				   
			)
			omsoFlatEnty.wws_head_status =( rs.getInt("wws_status_head"))
			omsoFlatEnty.wws_child_status =( rs.getInt("wws_status_child"))
			omsoFlatEnty.oldDelDay = (rs.getDate("oldDelDay"))
			 omsoFlatEnty.newOrdNo= (rs.getInt("newOrdNo"))
      omsoFlatEnty.vorbest_id = (rs.getLong("oldOrdNr"))
	omsoFlatEnty			
  } // end of  defaultMapping() 
  
  def loadAll() = _load(qryForOrdHead + filterEnty.get.getWhereClauseForStockNotifiedorders , Nil)
  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: OMSOFlatEntity) = {}
  var filterEntity=0
  //def update(entity: OMSOFlatEntity) = {}

  val cudGlue = new OMSOCUDGlue()
  var utilGlue:Option[OMUtilGlue] = None
  
  /** 
   * Prepare the list of order entities, based on given filter criteria. 
   */
  def getOrders(): ListBuffer[OMSOOrderEntity] = {	
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMSO getOrders process started.")
    val con = RootApp.datasource.getConnection()
    var lbFinalOrders = new ListBuffer[OMSOOrderEntity]
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    try {
      log.info("START OF  getOrders")
      con.setAutoCommit(false)
      if (filterEnty != None) {
      utilGlue = Some(new OMUtilGlue())
        
        /* Get the In Memory Article Information */
        if(filterEnty.get.delDayFrom != null){
        if(!DateUtil.isCurrDateMinus30(filterEnty.get.delDayFrom)) {
          try {
            filterEntity=filterEnty.get.puar
            articleMD = RootApp.proxyMD.getArticleInfoMap(validityDate = if (filterEnty.get.delDayFrom != null) filterEnty.get.delDayFrom else DateUtil.today)
          } catch {
            case e: Exception => {
              throw new Exception("  In memory data not loaded.Please contact Administrator...")
            }
          }
        }
        }

        val qryForOrders = qryForOrdHead + filterEnty.get.getWhereClauseForStockNotifiedorders + filterEnty.get.getWhereClause()
        log.debug("qryForOrders:=>" + qryForOrders)

        /*get all the flat order entities */
        val flatLb = _load(qryForOrders, Nil)

        val lbOrders = ListBuffer().++=:(flatLb.groupBy(omOrdFunc).map(ele => omOrdWithArtsFunc(ele._1, ele._2)).toList)

        
         if (lbOrders.size > 0) getSuppNr(lbOrders, con)
        
        /*set the additional  article information */
        if (lbOrders.size > 0) setArticleInfo(lbOrders, articleMD, con)

        
        
        if (lbOrders.size > 0) setStatus4Wait(lbOrders)

        /*apply filter for sgNr,artDesc,subSysNr */
        if (lbOrders.size > 0) applyArtFilter(lbOrders)

        

        /*build only orders which exists articles list */
        if (lbOrders.size > 0)     lbFinalOrders =   lbOrders.filter(_.articles.size > 0)
        
        /*set the moq and factor for the article and supplier combination at supplier level		 	 */
        log.debug("Start setSuppMOQAndFactor ...Call=>")
        if (lbOrders.size > 0) setSuppMOQAndFactor(lbOrders, con)
        log.debug("After setSuppMOQAndFactor ...Call=>")

         /*set packing type information details*/
         log.debug("Start setpackingType ...Call=>")
        if (lbOrders.size > 0) setVAInfo(lbOrders, con)
        log.debug("After setpackingType ...Call=>")
        
        /* setting the BUBP price for the order entity  */
        log.debug("Start setBUBP ...Call=>")
        if (lbOrders.size > 0) setBUBP(lbOrders, con)
        log.debug("End setBUBP ...  Call=>")
        
        /* setting the BUBP price for the order entity  */
        log.debug("Start Set Linked orders ...Call=>")
        if (lbOrders.size > 0) setLinkedOrds(lbOrders, con)
        log.debug("End Set Linked orders ...  Call=>")

        /* setting number of distributions for the order   */
        log.debug("Start getDistdelDays ...Call=>")
        if (lbOrders.size > 0) getDistDelDays(lbOrders, con)
        log.debug("End getDistdelDays ...  Call=>")
        

        /* set the GI information for the given order   */
        log.debug("Start isGIExists ...Call=>")
        if (lbOrders.size > 0) isGIExists(lbOrders, con)
        log.debug("End isGIExists ...  Call=>")
        
                /* set the distribution status    */
        log.debug("Start setDistStatus ...Call=>")
        if (lbOrders.size > 0) setDistStatus(lbOrders, con)
        log.debug("End setDistStatus ...  Call=>")
        
        filterEnty.get.puarId=getEksgId( filterEnty.get.puar,con)
        
        ArticleAdditionalInfoUtil.setOMArtAddlInfo(lbFinalOrders,con)
        debugInfo(lbOrders)

        /* Commit the total transaction */
        con.commit()
        log.info("End getOrders")

      } // end of  filterEnty != None
    } catch {
      case e: Exception => {
        log.error("getOrders() operation is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
		log.info(s"${RootAppConstants.TRANS_END} OMSO getOrders process ended.")
	  if(utilGlue.isDefined) {
    	//utilGlue.get.closeStatements
    	utilGlue = None
      }
      if (con != null) con.close()
    } //end of try	  
    lbFinalOrders
  } // end of getOrders
  
  
  
 
  
   /**
   * To validate given dc del date
   */
  
   def checkvalidDelDateForDC(dcNum:Int,  ordDate:Date,delDay: Date): (String,String) = {
     var stmt: CallableStatement = null
     val con = RootApp.datasource.getConnection()
    
    /** Get the In Memory Article Information */
    try {
      stmt = con.prepareCall("{call zb020k01.VALIDATE_DC_DEL_DATE(?,?,?,?)}")
      log.debug(" checkvalidDelDateForDC: procedure  call zb020k01.VALIDATE_DC_DEL_DATE(?,?,?,?) ")
      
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
  
  /* To set MMS BUBP price  */
  /*
   *  UFM-572 SDCORP-242323 -- MCC DE UFM | Stock order Del day update is not possible in OM
   * */
  def setBUBP(lbOrders: ListBuffer[OMSOOrderEntity], con: Connection): Unit = {

    var defBUBPParamStmt: PreparedStatement = null;
    var prstBUBPIns: PreparedStatement = null;
    var prstZTAIns: PreparedStatement = null;
	var prstZTAdelete: PreparedStatement = null
    var defRs: java.sql.ResultSet = null

    try {

      defBUBPParamStmt = con.prepareStatement(defBUBPParamQuery.toString())
      prstBUBPIns = con.prepareStatement(tempCalcBUBPQuery.toString())
      prstZTAIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
	  prstZTAdelete = con.prepareStatement("delete  ZB_TEMP_ARTVARGEBI ")
     prstZTAdelete.execute()

      //QC22390:30102013
        lbOrders.map(_.articles.map(_.avg)).flatten.distinct.foreach(avg => {
          prstZTAIns.setInt(1, avg.artNo)
          prstZTAIns.setInt(2, avg.varNo)
          prstZTAIns.setInt(3, avg.gebNo)
          prstZTAIns.addBatch()
        }) // end of article loop

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstZTAIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      log.debug(" prstBUBPIns:" + tempCalcBUBPQuery.toString())
      /* inserting 	data from ma_var_lief_dat to GTT table  "zb_temp_calc_bubp" */
      prstBUBPIns.execute()      
      
      log.debug(" defBUBPParamStmt:" + defBUBPParamQuery.toString())
      
      /* Getting the default BUBP parameter */
      defRs = defBUBPParamStmt.executeQuery()
      var defBUBParam: Int = 0
      while (defRs.next()) {
        defBUBParam = defRs.getInt("bubpDefParam")
      } //end of while

      log.debug("defBUBParam:" + defBUBParam)

      lbOrders.foreach(ordEle => {
        ordEle.articles.foreach(eleArt => {
          val defBUBPDate = if (defBUBParam == 1) ordEle.delDay else ordEle.ordDay
          /*Get the bubp price for the given article ,var,suppNr and date */
          val bewBubpPrice = utilGlue.get.getBUBPPrice(eleArt.avg, ordEle.suppNo, ordEle.ordDay, ordEle.delDay, defBUBPDate,con)
       
          eleArt.mmsBubp_=(bewBubpPrice)
        }) // end of article
      }) // end of article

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
      if (defRs != null) defRs.close()
      if (defBUBPParamStmt != null) defBUBPParamStmt.close()
      if (prstBUBPIns != null) prstBUBPIns.close()
      if (prstZTAIns != null) prstZTAIns.close()
      if (prstZTAdelete != null) prstZTAdelete.close()
    } //end of try

  } //end of setBUBP 
  
  
  
  
  val omOrdFunc = (omfEntity:OMSOFlatEntity) => {
    val enty = OMSOOrderEntity(omfEntity.ordNo, omfEntity.ordType, omfEntity.ordDay, omfEntity.delDay, omfEntity.suppNo, omfEntity.suppName, omfEntity.dcNo, omfEntity.ord_tid, omfEntity.projectId, omfEntity.ordStatus)
    enty.orgDelDay_=(omfEntity.delDay)
    enty.oldDelDay_=(omfEntity.oldDelDay)
    enty.vorbest_id_=(omfEntity.vorbest_id) 
    enty.statusWWS_=(omfEntity.wws_head_status)
    enty
  }
  val omArtFunc = (omfEntity:OMSOFlatEntity) => {
    val enty = OMSOArticleEntity( 0,omfEntity.art, omfEntity.varient, omfEntity.gebi, "", omfEntity.phyQty, omfEntity.ordQty, omfEntity.distQty, omfEntity.price, 0f, false, omfEntity.subSys, omfEntity.projArtId,omfEntity.orgOrdQty,omfEntity.orgPrice,omfEntity.articleStatus,false,omfEntity.delDay)
    enty.newOrdNr_=(omfEntity.newOrdNo)
    enty.statusWWS_=(omfEntity.wws_child_status)
    enty
  }
  
  val omOrdWithArtsFunc = (omfEnty:OMSOOrderEntity, liFlatEnty:List[OMSOFlatEntity]) => { omfEnty.articles_=(ListBuffer().++=:(liFlatEnty.map(omArtFunc(_)))); omfEnty }

  def setStatus4Wait(lbOrders: ListBuffer[OMSOOrderEntity])={
    lbOrders.foreach ( ele => {
      if(ele.ordStatus==RootAppConstants.STATUS_DAT_UPD && ele.statusWWS>1) ele.ordStatus_=(RootAppConstants.STATUS_EXP)
      else if(ele.ordStatus==RootAppConstants.STATUS_PRE_DEL && ele.statusWWS>1) ele.ordStatus_=(RootAppConstants.STATUS_DEL)
      else if((ele.ordStatus==RootAppConstants.STATUS_PRE_DEL || ele.ordStatus==RootAppConstants.STATUS_DAT_UPD)&& ele.statusWWS==1) ele.ordStatus_=(RootAppConstants.STATUS_WWS)
      ele.articles.foreach ( ae => {
        if(ae.artStatus==RootAppConstants.STATUS_PRE_DEL && ae.statusWWS>1) ae.artStatus_=(RootAppConstants.STATUS_DEL)
        else if(ae.statusWWS>1 && ae.artStatus!=RootAppConstants.STATUS_DEL && ae.artStatus!=RootAppConstants.STATUS_CLO ) ae.artStatus_=(RootAppConstants.STATUS_EXP)
        else if(ae.statusWWS==1  ) ae.artStatus_=(RootAppConstants.STATUS_WWS)
        else if(ele.ordStatus == RootAppConstants.STATUS_ORDER_NOTIFIED && ae.artStatus == null) ae.artStatus = ""
        else if(ele.ordStatus == RootAppConstants.STATUS_EXP && ae.artStatus == null) ae.artStatus = ""
        //else if(ele.ordStatus == RootAppConstants.STATUS_DAT_UPD && ae.artStatus == null) ae.artStatus = ""    //revert code for ufm-959
        //if(ele.ordStatus==RootAppConstants.STATUS_EXP && null==ae.artStatus)ae.artStatus_=(RootAppConstants.STATUS_EXP)
      } )
    })
  }
  
 /**
  * set the article information like article desc , sg nr, cbbnr etc..from "In Memory Data"
  */
  def setArticleInfo(lbOrders: ListBuffer[OMSOOrderEntity], artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity], con: Connection): Unit = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMSO setArticleInfo process started.")
    var prst: PreparedStatement = null
    lbOrders.foreach(ordEle => {
      ordEle.articles.foreach(artEle => {
        if (artMD!=null && artMD.contains(artEle.avg)) {

          artEle.desc_=(artMD.get(artEle.avg).get.articleDescription)
          artEle.subSys_=((artMD.get(artEle.avg).get.subSysNr))
          artEle.sgNr_=((artMD.get(artEle.avg).get.sgNr))
          artEle.merchGrp_=((artMD.get(artEle.avg).get.merchandiseGroup))
          artEle.kgPiece_=((artMD.get(artEle.avg).get.kgpiece))
          artEle.sortText = (artMD.get(artEle.avg).get.sortText)
          artEle.fullsortText = if(getsortFullText(artMD.get(artEle.avg).get.artno, artMD.get(artEle.avg).get.varno)!=null) getsortFullText(artMD.get(artEle.avg).get.artno, artMD.get(artEle.avg).get.varno) else ""
          artEle.sizeText = (artMD.get(artEle.avg).get.sizeText)
          artEle.cbb = (artMD.get(artEle.avg).get.cntBundle)          
        } else {
          try {
            prst = con.prepareStatement(artInfoQry.toString())

            prst.setInt(1, RootApp.vl_HierLfd)
            prst.setInt(2, artEle.art)
            prst.setInt(3, artEle.variant)
            prst.setInt(4, artEle.gebi)
            prst.setDate(5, DateUtil.toSqlDate(ordEle.ordDay))
            prst.setDate(6, DateUtil.toSqlDate(ordEle.ordDay))
            prst.setDate(7, DateUtil.toSqlDate(ordEle.ordDay))

            val rs = prst.executeQuery()
            while (rs.next()) {
              val artDesc = rs.getString("artDesc")
              val content_bundle = rs.getInt("content_bundle")
              val sgNr = rs.getInt("sgNr")
              val subsys = rs.getInt("subsys")
              val merchandiseGroup = rs.getString("merchandiseGroup")
              val sorttext = rs.getString("sorttext")
              val sizetext = rs.getString("sizetext")
              artEle.kgPiece= rs.getInt("kgpiece")
              artEle.desc_=(artDesc)
              artEle.subSys_=(subsys)
              artEle.sgNr_=(sgNr)
              artEle.merchGrp_=(merchandiseGroup)
              artEle.sortText = (sorttext)
              artEle.fullsortText =if(getsortFullText(artEle.art, artEle.variant)!=null) getsortFullText(artEle.art, artEle.variant) else ""
              artEle.sizeText = (sizetext)
              artEle.cbb = (content_bundle)
            } // end of while loop
            if (rs != null) rs.close()
          } catch {
            case sqlE: SQLException => {
              log.error("setArticleInfo  failed:" ,sqlE)
              throw sqlE
            }
            case e:Throwable => {
              log.error("setArticleInfo  failed:" ,e)
              throw e
            }
          } finally {
			log.info(s"${RootAppConstants.TRANS_END} OMSO setArticleInfo process ended.")
            if (prst != null) prst.close()
          } //end of try

        } // end of else 
        try {
          prst = con.prepareStatement(artPromoInfo.toString())

          prst.setInt(1, artEle.art)
          prst.setInt(2, artEle.variant)
          prst.setInt(3, artEle.gebi)
          prst.setDate(4, DateUtil.toSqlDate(ordEle.ordDay))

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

      }) // end of article loope 		  
    }) // end of order list loop
  } // end  setArticleInfo

  
  
    /**
     * Preparation of filtered artikels 
     */
    def applyArtFilter (lbOrders: ListBuffer[OMSOOrderEntity]): Unit = {

      /*
	     * Filtered artikels based on the  sgNo 
	     */
	    if(filterEnty.get.sgNr != null && !filterEnty.get.sgNr.equals("")){
	      applySgNrFilter(UFMUtils.doSplit(filterEnty.get.sgNr),lbOrders) // pass hmResult as parameter
	    }

	    
	    /*
	     * Filtered artikels based on the  subSysNr 
	     */
	    if(filterEnty.get.subSysNr != null && !filterEnty.get.subSysNr.equals("")){
	      applySubSysNrFilter(UFMUtils.doSplit(filterEnty.get.subSysNr),lbOrders) // pass hmResult as parameter
	    }	    
	    
	    
	    /*
	     * Filtered artikels based on the  artDesc 
	     */
	    if(filterEnty.get.artDesc != null && !filterEnty.get.artDesc.equals("")){
	      applyArtDescFilter(filterEnty.get.artDesc,lbOrders) // pass hmResult as parameter
	    }	    
	      
       
      if(filterEnty.get.merGroupId != null && !filterEnty.get.merGroupId.equals("")){
        getArtBsdOnMerchandiseGroupSearch(UFMUtils.doSplit(filterEnty.get.merGroupId),lbOrders) // pass hmResult as parameter
      } 
      
      

      
  	} //end of applyArtFilter

  /** 
	* Get the valid articles based on artikel description, search 
	*/
  def applyArtDescFilter(artDesc: String, lbOrders: ListBuffer[OMSOOrderEntity]): Unit = {

    /* Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /* Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")

        lbOrders.foreach(ordEle => {
          val lbArtEny = new ListBuffer[OMSOArticleEntity]
          ordEle.articles.foreach(ele => if (ele.desc.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
            lbArtEny.append(ele)
          })
          ordEle.articles.clear()
          ordEle.articles.appendAll(lbArtEny)
        }) // end of lbOrders loop 		      

      } else if (artDesc.trim().startsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")

        lbOrders.foreach(ordEle => {
          val lbArtEny = new ListBuffer[OMSOArticleEntity]
          ordEle.articles.foreach(ele => if (ele.desc.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
            lbArtEny.append(ele)
          })
          ordEle.articles.clear()
          ordEle.articles.appendAll(lbArtEny)
        }) // end of lbOrders loop 			      

      } else if (artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")

        lbOrders.foreach(ordEle => {
          val lbArtEny = new ListBuffer[OMSOArticleEntity]
          ordEle.articles.foreach(ele => if (ele.desc.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
            lbArtEny.append(ele)
          })
          ordEle.articles.clear()
          ordEle.articles.appendAll(lbArtEny)
        }) // end of lbOrders loop 			     

      } else {
        var descCriteria = artDesc

        lbOrders.foreach(ordEle => {
          val lbArtEny = new ListBuffer[OMSOArticleEntity]
          ordEle.articles.foreach(ele => if (ele.desc.trim.equalsIgnoreCase(descCriteria.trim())) {
            lbArtEny.append(ele)
          })
          ordEle.articles.clear()
          ordEle.articles.appendAll(lbArtEny)
        }) // end of lbOrders loop 		      

      } // end of else 
    } // end of "artDesc" null check

  } //end of applyArtDescFilter	  
  
  def getArtBsdOnMerchandiseGroupSearch(merchGrp: String, lbOrders: ListBuffer[OMSOOrderEntity]): Unit = {
  
    /* Apply article description filter, on master list */
    if (merchGrp != null && merchGrp.trim() != "") {
      /* Wild card search */
       if (merchGrp.trim().endsWith("/")) {
        
        lbOrders.foreach(ordEle => {
          val lbArtEny = new ListBuffer[OMSOArticleEntity]
          ordEle.articles.foreach(ele => if (ele.merchGrp.trim().toLowerCase.startsWith(merchGrp.trim().toLowerCase)) {
            lbArtEny.append(ele)
          })
          ordEle.articles.clear()
          ordEle.articles.appendAll(lbArtEny)
        }) // end of lbOrders loop           

      } else {        
        lbOrders.foreach(ordEle => {
         val lbArtEny = new ListBuffer[OMSOArticleEntity]
          ordEle.articles.foreach(ele => if (ele.merchGrp.trim.equalsIgnoreCase(merchGrp.trim())) {
            lbArtEny.append(ele)
          })
           ordEle.articles.clear()
           ordEle.articles.appendAll(lbArtEny)

        }) // end of lbOrders loop          

      } // end of else 
   } // end of "artDesc" null check

  } //end of applyArtDescFilter   
  
  
  

  /** 
	* Get the valid articles based on sgNo search
	*/
  def applySgNrFilter(sgNr: String, lbOrders: ListBuffer[OMSOOrderEntity]): Unit = {
    if (sgNr != null && sgNr.trim() != "") {
      val arrSg: Array[String] = if (sgNr.contains(',')) sgNr.split(',')
      else Array("")
      if (sgNr.contains(',')) {
        lbOrders.foreach(ordEle => {
          val lbArtEny = new ListBuffer[OMSOArticleEntity]
          for (x <- arrSg) {
            if (checkIfNumber(x)) {
              val lbSgNr = ordEle.articles.filter(_.sgNr == x.toInt)
              lbArtEny.appendAll(lbSgNr)

            } // end of number check 
          } // end of for loop
          ordEle.articles.clear()
          ordEle.articles.appendAll(lbArtEny)
        }) // end of lbOrders loop  
      } else {
        if (checkIfNumber(sgNr)) {
          lbOrders.foreach(ordEle => {
            val lbSgNr = ordEle.articles.filter(_.sgNr == sgNr.toInt)
            ordEle.articles.clear()
            ordEle.articles.appendAll(lbSgNr)
          }) // end of lbOrders loop 
        }
      }
    }

  } //end of applySgNrFilter		    

  /** 
	* Get the valid articles based on subSysNr search
	*/
  def applySubSysNrFilter(subSysNr: String, lbOrders: ListBuffer[OMSOOrderEntity]): Unit = {
    if (subSysNr != null && subSysNr.trim() != "") {
      val arrSg: Array[String] = if (subSysNr.contains(',')) subSysNr.split(',')
      else Array("")
      if (subSysNr.contains(',')) {
        lbOrders.foreach(ordEle => {
          val lbArtEny = new ListBuffer[OMSOArticleEntity]
          for (x <- arrSg) {
            if (checkIfNumber(x)) {
              val lbSubSys = ordEle.articles.filter(_.subSys == x.toInt)
              lbArtEny.appendAll(lbSubSys)

            } // end of number check 
          } // end of for loop
          ordEle.articles.clear()
          ordEle.articles.appendAll(lbArtEny)
        }) // end of lbOrders loop  
      } else {
        if (checkIfNumber(subSysNr)) {
          lbOrders.foreach(ordEle => {
            val lbSubSys = ordEle.articles.filter(_.subSys == subSysNr.toInt)
            ordEle.articles.clear()
            ordEle.articles.appendAll(lbSubSys)
          }) // end of lbOrders loop 
        }
      }
    }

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
  }// end of checkIfNumber
  
  
  
  /**
    * set supplier  MOQ and FACTOR for each  article 
	*/
  def setSuppMOQAndFactor(lbOrders: ListBuffer[OMSOOrderEntity], con: Connection) = {
    val pStmt = con.prepareStatement(artSuppMOQFactorQuery)
     var pstmtt = con.prepareStatement(artSupMOQQuery)
    var rs: java.sql.ResultSet = null
    var resultSet:java.sql.ResultSet = null
    try {
      log.debug("artSuppMOQFactorQuery:" + artSuppMOQFactorQuery)
      lbOrders.foreach(ordEle => {
        ordEle.articles.foreach(eleArt => {

          /* set the input values */
          pStmt.setInt(1, eleArt.art)
          pStmt.setInt(2, eleArt.variant)
          pStmt.setInt(3, eleArt.gebi)
          pStmt.setInt(4, ordEle.suppNo)
          pstmtt.setInt(1, eleArt.art)
					pstmtt.setInt(2, eleArt.variant)
					pstmtt.setInt(3, eleArt.gebi)
					pstmtt.setInt(4, ordEle.suppNo)
				 	resultSet = pstmtt.executeQuery()
          rs = pStmt.executeQuery()
          var moq = 1f; var suppFactor = false;
           if(resultSet.next())
						  {
               eleArt.isFromLocalSupMoq = true
						    moq = resultSet.getFloat("moq")
						    if(rs.next()){
						      suppFactor  = if(rs.getInt("isMultiple") == 0) false else true}
						  }else if(rs.next()){
						   moq 		= rs.getFloat("moq")
							 suppFactor  = if(rs.getInt("isMultiple") == 0) false else true
						  }
							eleArt.moq 	   = moq
							eleArt.factor = suppFactor
        })
      }) // end of order loop
    } catch {
      case sqlE: SQLException => {
        log.error("setSuppMOQAndFactor()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("setSuppMOQAndFactor()  failed:" ,e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
       if (pstmtt != null) pStmt.close()
      if (resultSet != null) rs.close()
    } //end of finally
  } // end of setSuppMOQAndFactor  

  
   /*
   * set  va  Info
   */
  def setVAInfo(lbArtEnt: ListBuffer[OMSOOrderEntity], con: Connection) = {

    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(vaQry.toString())
      log.debug(" vaQry.toString():" + vaQry.toString())

      lbArtEnt.foreach(eleArt => {
        eleArt.articles.foreach(ele=>{
        val packingType = getVA(ele.art, ele.gebi, con, pStmt)
        ele.pt_=(packingType) // set the VA
      }) // end of article
    })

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
  
  /**
   * get the distribution delivery days for the given order 
   */
  def getDistDelDays(lbOrders: ListBuffer[OMSOOrderEntity], con: Connection) = {
    var pStmt:PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      log.debug("getDistDelDays:" + qry2GetDistDelDays(""))
      lbOrders.foreach(ordEle => {
        var ordNrs = ordEle.ordNo+""   
        if(ordEle.linkedOrdnrs.size > 0) ordNrs = ordNrs + ","+ordEle.linkedOrdnrs.mkString(",")
        pStmt = con.prepareStatement(qry2GetDistDelDays(ordNrs))
        rs = pStmt.executeQuery()
        while (rs.next()) {
          ordEle.liDistDelDay.append(DateUtil.toUtilDate( rs.getDate("distDelDay")) )
        } //end of while	
      }) // end of order loop
    } catch {
      case sqlE: SQLException => {
        log.error("getDistDelDays()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("getDistDelDays()  failed:" ,e)
        //throw e
      } 
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
  } // end of setNoOfDist  
  
   /**
   * set the linked orders for the given order  
   */
  def setLinkedOrds(lbOrders: ListBuffer[OMSOOrderEntity], con: Connection) = {
    val pStmt = con.prepareStatement(qry2GetLinkedOrds)
    var rs: java.sql.ResultSet = null
    try {
      val ordNrSet = lbOrders.groupBy(_.ordNo).keySet
      log.debug("getDistDelDays:" + qry2GetLinkedOrds)
      lbOrders.foreach(ordEle => {
        pStmt.setInt(1, ordEle.ordNo)
        pStmt.setInt(2, ordEle.ordNo)
        pStmt.setInt(3, ordEle.ordNo)
        pStmt.setInt(4, ordEle.ordNo)
        rs = pStmt.executeQuery()
        while (rs.next()) {
          if (ordEle.ordNo != rs.getInt(1)) {
            ordEle.linkedOrdnrs.+=(rs.getLong(1))
            val ordEntity = OMSOOrderEntity(rs.getInt(1), ordEle.ordType, ordEle.ordDay, ordEle.delDay, ordEle.suppNo, ordEle.suppName, ordEle.dcNo, rs.getInt(2), rs.getLong(3), ordEle.ordStatus)
            if (ordNrSet.contains(rs.getInt(1))) ordEntity.isOrdExistInList = true
            ordEle.linkedOrds.+=(ordEntity)
          }
        } //end of while  
      }) // end of order loop
    } catch {
      case sqlE: SQLException => {
        log.error("setLinkedOrds()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("setLinkedOrds()  failed:" ,e)
        //throw e
      } 
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
  } // end of setLinkedOrds  
  
  
  /**
   * set the GI information
   */
  def isGIExists(lbOrders: ListBuffer[OMSOOrderEntity], con: Connection) = {
    val pStmt = con.prepareStatement(qry2ChkGIExists)
    var rs: java.sql.ResultSet = null
    try {
      log.debug("qry2ChkGIExists:" + qry2ChkGIExists)
      lbOrders.foreach(ordEle => {
        pStmt.setInt(1, ordEle.tid)
        rs = pStmt.executeQuery()
        while (rs.next()) {
          ordEle.isGIExists = if( rs.getInt("cnt") != 0 ) true else false 
        } //end of while	
      }) // end of order loop
    } catch {
      case sqlE: SQLException => {
        log.error("isGIExists()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("isGIExists()  failed:" ,e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
  } // end of isGIExists   
 
  
  
 /**
   * set distribution status either NONE/NEW/EXP OR both NEW and EXP
   */
  def setDistStatus(lbOrders: ListBuffer[OMSOOrderEntity], con: Connection) = {
    var pStmt:PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      log.debug("qry2GetDistStatus:" + qry2GetDistStatus(""))
      lbOrders.foreach(ordEle => {
         var ordNrs = ordEle.ordNo+""   
        if(ordEle.linkedOrdnrs.size > 0) ordNrs = ordNrs + ","+ordEle.linkedOrdnrs.mkString(",")
        pStmt = con.prepareStatement(qry2GetDistStatus(ordNrs)) 
        rs = pStmt.executeQuery()
        while (rs.next()) {
          ordEle.liDistStatus.append(rs.getString("distStatus"))  
        } //end of while	
      }) // end of order loop
    } catch {
      case sqlE: SQLException => {
        log.error("setDistStatus()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("setDistStatus()  failed:" ,e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
  } // end of setDistStatus 
  
  
  
  
  /**
    * set supplier  MOQ and FACTOR for each  article 
	*/
  def setSuppMOQAndFactor(lbOmArts: ListBuffer[OMSOArticleEntity], suppNo:Int): ListBuffer[OMSOArticleEntity] = {
    val con = RootApp.datasource.getConnection()
    val pStmt = con.prepareStatement(artSuppMOQFactorQuery)
    var rs: java.sql.ResultSet = null
    try {
      log.debug("artSuppMOQFactorQuery:" + artSuppMOQFactorQuery)
        lbOmArts.foreach(eleArt => {
          /* set the input values */
          pStmt.setInt(1, eleArt.art)
          pStmt.setInt(2, eleArt.variant)
          pStmt.setInt(3, eleArt.gebi)
          pStmt.setInt(4, suppNo)
          rs = pStmt.executeQuery()
          var moq = 1f; var suppFactor = false;
          while (rs.next()) {
            moq = rs.getFloat("moq")
            suppFactor = if (rs.getInt("isMultiple") == 0) false else true
          } //end of while	
          eleArt.moq = moq
          eleArt.factor = suppFactor
        }) //end of article lopp
    } catch {
      case sqlE: SQLException => {
        log.error("setSuppMOQAndFactor()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("setSuppMOQAndFactor()  failed:" ,e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    
    lbOmArts
  } // end of setSuppMOQAndFactor  


  /**
   * To do the data sync operation of a given list of articles
   */
  def doSync(lbOrdEnt: ListBuffer[OMSOOrderEntity]): Int = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMSO doSync process started.")
    var retResult = 0
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false)

      if (filterEnty != None) {
        lbOrdEnt.foreach(eleOrd => {
         if(eleOrd.ordStatus.equalsIgnoreCase(RootAppConstants.ORDER_STATUS_NOTIFIED))cudGlue.doNotifiedUpdOrds(eleOrd, filterEnty, con)
         else cudGlue.doUpdOrds(eleOrd, filterEnty, con)
        })

      } // end of if check 
      /* Commit the total transaction */
      con.commit()
    } catch {
      case e: Exception => {
        retResult = -1
        log.error("Data sync operation of Order save/update is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
	  log.info(s"${RootAppConstants.TRANS_END} OMSO doSync process ended.")
      if (con != null) con.close()
    } //end of try
    retResult
  } //end of doSync	 
  
  
  
  /**
   * To do the data sync operation of a given list of articles
   */
  def doUpdateNewStockOrder(lbOrdEnt: ListBuffer[OMSOOrderEntity]): Int = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMSO doUpdateNewStockOrder process started.")
    var retResult = 0
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false)

      if (filterEnty != None) {
        lbOrdEnt.foreach(eleOrd => {
          //cudGlue.doUpdOrds(eleOrd, filterEnty, con)
          retResult= doupdateNewStocOrder(eleOrd, filterEnty, con)
        })

      } // end of if check 
      /* Commit the total transaction */
      con.commit()
    } catch {
      case e: Exception => {
        retResult = -1
        log.error("Data sync operation of Order save/update is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
	  log.info(s"${RootAppConstants.TRANS_END} OMSO doUpdateNewStockOrder process ended.")
      if (con != null) con.close()
    } //end of try
    retResult
  } //end of doSync	

  /**
   * This method will the update the order qty/ new price / old price for an article(s)
   * Update article is nothing but setting the
   * bestell_menge  column in zb_lief_bestellung for order qty update
   * Quantity update of an  article setting the column  artikel_status  in zb_lief_bestellung to 'QU_UPD'
   */
  def doQtyUpd(lbOrdEnt: ListBuffer[OMSOOrderEntity]): Int = {
    var retResult = 0
    val con = RootApp.datasource.getConnection()
    try {

      if (filterEnty != None) {
        lbOrdEnt.foreach(eleOrd => {
          cudGlue.doQtyUpd(eleOrd, filterEnty, con)
        })
      }

    } catch {
      case e: Exception => {
        retResult = -1
        log.error("doQtyUpd() operation of  is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try
    retResult
  }

  /**
   * This method will the update the order qty/ new price / old price for an article(s)
   * Update article is nothing but setting the
   * ek_preis_eur   column in zb_lief_bestellung for new price update
   * ek_preis_eur_letzt   column in zb_lief_bestellung for old price update
   * price update of and  article setting the column  artikel_status  in zb_lief_bestellung to 'PR_UPD'
   */
  def doPriceUpd(lbOrdEnt: ListBuffer[OMSOOrderEntity]): Int = {
    var retResult = 0
    val con = RootApp.datasource.getConnection()
    try {

      if (filterEnty != None) {
        lbOrdEnt.foreach(eleOrd => {
          cudGlue.doPriceUpd(eleOrd, filterEnty, con)
        })
      }
    } catch {
      case e: Exception => {
        retResult = -1
        log.error("doPriceUpd() operation of  is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try
    retResult
  }

  /**
   * Using this method search article add to article block
   */
  def getNewArticles(liArtResEntity: List[ArtResultEntity], suppNo: Int, delDay: java.util.Date): ListBuffer[OMSOArticleEntity] = {
    var result = new ListBuffer[OMSOArticleEntity]()
    liArtResEntity.foreach(are => {
      val artEnty = OMSOArticleEntity(0,are.art_no, are.varnr, are.gebi_nr, are.art_bez, 0, 0, 0, 0, 0, false, are.subSysNo, are.projArtId, 0, 0, "", false, delDay)
      artEnty.mmsBubp_=(are.bubp.toFloat)
      artEnty.cbb = are.cbb
      result +=artEnty 
    })

    if (result.size > 0) setSuppMOQAndFactor(result, suppNo)
    
    /*set packing type information details 
        if (result.size > 0) setVAInfo(result, con)
*/
    val con = RootApp.datasource.getConnection()
    try {
      ArticleAdditionalInfoUtil.setOMArtAddlInfo(result, con)
    } catch {
      case e: Exception => {
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    result
  } // end of  getNewArticles
    
  def getArticles(ordTid: Int) = {
    new ListBuffer[OMSOArticleEntity]
  }

  def getStores(avg: ArtVarGeb, dc: Option[Int]) = {
    new ListBuffer[OMSOStoreEntity]
  }

  
  /** 
   * The method is to log the prepared stock order entities information 
   * Call this method to log complete entity information for debug 
   */
  def debugInfo(lbOrders: ListBuffer[OMSOOrderEntity]) = {
    log.debug("==================Start Debug Information=======================================")
    lbOrders.foreach(ordEle => {
      log.debug(" ordNr:" + ordEle.ordNo + " ordType:" + ordEle.ordType + " ordDay:" + ordEle.ordDay + " delDay:" + ordEle.delDay)
      log.debug("=====================")
      log.debug(" suppNr:" + ordEle.suppName + " suppName:" + ordEle.suppName)
      ordEle.articles.foreach(artEle => {
        log.debug(" artNr:" + artEle.art + " varnr:" + artEle.variant + " gebiNr:" + artEle.gebi + " projArtId:" + artEle.projArtId + " artStatus:"+artEle.artStatus)
      })
    })
    log.debug("=====================End Debug Information=======================================")

  } //end of debugInfo	
  
  /*get article list from In memory */
  def getMDArticleList(modalEntity:OMSOArticleEntity) = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMSO getMDArticleList process started.")
    /** Get the In Memory Article Information */
	log.info(s"${RootAppConstants.TRANS_BEGIN} Get the In Memory Article Information process started.")
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    try {
      Option(modalEntity) match {
        case Some(filter) => {
          mdArtList = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(if(modalEntity.delDate==null)new Date else modalEntity.delDate).values.toList).filter(_.eksg == filterEnty.get.puar)
          if (modalEntity.projArtId != 0l) {
            mdArtList = mdArtList.filter(_.projektartikelId == modalEntity.projArtId)
          }
        }
        case None => /* Nothing to do*/
      }// end of match 
      
    } catch {
      case e: Exception => {
        log.debug(" In Memory Article  Failed:" + e)
        throw new Exception("  In memory data not loaded.Please contact Administrator...")
      }
    }
	log.info(s"${RootAppConstants.TRANS_END} Get the In Memory Article Information process ended.")
    log.debug(" In Memory Article  size:" + mdArtList.size)
	log.info(s"${RootAppConstants.TRANS_END} OMSO getMDArticleList process ended.")
    mdArtList
  } //end of getMDArticleList  
  
  
  
  /**
   * To get supplier entities from In memory
   */
  def getSupplierList(modalEntity: OMSOArticleEntity) :ListBuffer[SuppResultEntity]= {
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMSO getSupplierList process started.")
    var con: Connection = null
    var supList = ListBuffer[SuppResultEntity]()
    var prstIns: PreparedStatement = null
    var prstTempIns: PreparedStatement = null
    var prst: PreparedStatement = null

    try {
      con = RootApp.datasource.getConnection()
      con.setAutoCommit(false)
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
      /** Inserting filtered articles into temp table and joining with the article supplier master data tables */
      ListBuffer[OMSOArticleEntity]().+=(modalEntity).foreach(art => {
        prstIns.setInt(1, modalEntity.art)
        prstIns.setInt(2, modalEntity.variant)
        prstIns.setInt(3, modalEntity.gebi)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /** Insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.*/
      val frt = if (modalEntity.filterEntySupNo != "" && modalEntity.filterEntySupNo != null) modalEntity.filterEntySupNo.toInt else 0
      val tempInsQry = getTempArtVarGebiSuppQuery() + getTempAVGSuppQryWhereClause(if (modalEntity.filterEntySupNo != "" && modalEntity.filterEntySupNo != null) modalEntity.filterEntySupNo.toInt else 0)
      prstTempIns = con.prepareStatement(tempInsQry)
      log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)

      log.debug("Start  tempArtVarGebiSuppQuery...Call=>" + System.currentTimeMillis())
      prstTempIns.execute()
      log.debug("End  tempArtVarGebiSuppQuery...  Call=>" + System.currentTimeMillis())

      /** Prepare the artikel and supplier query by taking the selected input */
      val frht = if (modalEntity.filterEntySupNo != "" && modalEntity.filterEntySupNo != null) modalEntity.filterEntySupNo.toInt else 0
      val artSuppQuery = getArtSuppQryHead() + getArtSuppSerchQry4SuppExchange(new java.util.Date(), frht, modalEntity.filterEntySupName)

      log.debug("Query for Article  Supplier from master tables Info:" + artSuppQuery)
      val prst = con.prepareStatement(artSuppQuery.toString())

      prst.setInt(1, modalEntity.art)
      prst.setInt(2, modalEntity.variant)
      prst.setInt(3, modalEntity.gebi)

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
        log.error("getArtSuppList for a given filter criteria is failed:", sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("getArtSuppList for a given filter criteria is failed:", e)
        con.rollback()
        throw e
      }
    } finally {
	  log.info(s"${RootAppConstants.TRANS_END} OMSO getSupplierList process ended.") 		
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (con != null) con.close()
    } //end of try
    supList.distinct
  } //end of getSupplierList
  /**
   * To get the ordNr and  Tid    for the existing orders key
   */
  def getOrdNrAndTid(ordEntity: OMSOArticleEntity,mainEntity:OMSOOrderEntity, con: Connection, pstmt: PreparedStatement): (Boolean, Long, Long) = {
    var TID = -1L
    var ordNr = -1L
    var isOrdExist = false
    try {

      pstmt.setInt(1, ordEntity.suppNo) // lief_nr
      pstmt.setInt(2, mainEntity.dcNo) //lager_lief_nr
      pstmt.setDate(3, DateUtil.toSqlDate(mainEntity.delDay)) //liefer_dat
      pstmt.setLong(4, mainEntity.projectId) //projekt_xd_id
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        ordNr = rs.getLong("ordNr")
        TID = rs.getLong("tid")
        isOrdExist = true
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case e: Exception =>
        log.error("getOrdNrAndTid is failed", e)
        throw e
    }
    (isOrdExist, ordNr, TID)
  } //end of getOrdNrAndTid

  
  
  
 def saveStockOrder(ordList:ListBuffer[OMSOOrderEntity]):ListBuffer[OMSOOrderEntity]={
   
   val newStockOrders= new ListBuffer[OMSOOrderEntity]()
   
   ordList.foreach { ele =>{
     
     val articles=ele._articles.filter { supEle => supEle.suppNo!=0 && supEle.newOrdNr ==0}
     
     val articleSuppMap=articles.groupBy { sup => sup.suppNo }
     articleSuppMap.foreach{ artEle=>

    newStockOrders.++= (createStockOrder(artEle._2,ele))
     
     artEle._2.foreach { ele => ele.isSelected=true }
     
     }} }
 newStockOrders  
 }
 
  
 
 def setRunStatus4DSD(ordNumbers:String,newStatus:String)={
    var   con = RootApp.datasource.getConnection()
    var result = 0
    var pstmt: PreparedStatement = null
     var pstmt4Art: PreparedStatement = null
    try {
       val UpdOrdStatusToRUNQuery= getUpdOrdStatusToRUN(ordNumbers)
       val UpdOrdStatusToRUNQuery4Art= getUpdOrdStatusToRUN4Art(ordNumbers)
      pstmt = con.prepareStatement(UpdOrdStatusToRUNQuery)
      pstmt4Art = con.prepareStatement(UpdOrdStatusToRUNQuery4Art)
      log.debug(" DSDUpdateOrdTORUNStatusQuery : " + UpdOrdStatusToRUNQuery)
      log.debug(" DSDUpdateOrdTORUNStatusQuery : " + UpdOrdStatusToRUNQuery4Art)
      pstmt.setString(1, newStatus) // new Status
      result = pstmt.executeUpdate()  
      pstmt4Art.setString(1, newStatus) // new Status
      result = pstmt4Art.executeUpdate()
      
    } catch {
      case sqlE: SQLException => {
        log.error("updateDSDOrderStatus() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateDSDOrderStatus() operation is failed")
        result = -1
        throw e
      }
    } finally {
    if (pstmt != null) pstmt.close()
     if (pstmt4Art != null) pstmt4Art.close()
    
    if(con!=null){
       con.close()}
    } //end of try
    result
    
  }
  
 
 
   
  def getUpdOrdStatusToRUN(ordNums: String): String = {
  val UpdOrdStatusToRUNQuery = 
              """update zb_bestellung set bestell_status= ? where 
      bestell_nr in(""" + ordNums + """)"""  
         
              UpdOrdStatusToRUNQuery
  }


 def getUpdOrdStatusToRUN4Art(ordNums: String): String = {
  val UpdOrdStatusToRUNQuery = 
              """update zb_lief_bestellung set artikel_status= ? where 
      bestell_nr in(""" + ordNums + """)"""  
         
              UpdOrdStatusToRUNQuery
  }


 
  /**
   * To insert header record into ZB_BESTELLUNG table and call the method to insert into child table ZB_LIEF_BESTELLUNG.
   */
  def createStockOrder(lbOIEnty: ListBuffer[OMSOArticleEntity],ordEntity:OMSOOrderEntity): ListBuffer[OMSOOrderEntity] = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} OMSO createStockOrder process started.")
    var result = 0
    var insertQuery: String = ""
    var pstmt: PreparedStatement = null
    var tidPstmt: PreparedStatement = null
    var ordNrPstmt: PreparedStatement = null
    var ordNrTidPstmt: PreparedStatement = null
    val con=RootApp.datasource.getConnection()
    var TID = -1L
    var ordNr = -1L
    var execIdExisits: Boolean = false
    var newStockOrders= new ListBuffer[OMSOOrderEntity]()
    try {
      /* Get the required insert query to insert records in zb_bestellung */
      insertQuery = getInsertHeaderTabQuery
	    //log.info(s"${RootAppConstants.TRANS_BEGIN} OMSO createStockOrder Database call  process started.")
      pstmt = con.prepareStatement(insertQuery)

      /*
			 * To get the parent tid
			 */
      ordNrTidPstmt = con.prepareStatement(OrdNrTidQuery)

      log.debug(" getInsertHeaderTabQuery:" + insertQuery)

      val ordGroup = lbOIEnty.groupBy(ele => (  ele.suppNo ))

      ordGroup.foreach(ele => {
        TID = -1L; ordNr = -1L
        val ordGroupEntity = ele._2.head
        val ordNrandTid = getOrdNrAndTid(ordGroupEntity, ordEntity,con, ordNrTidPstmt)
        var isOrdExist = false
        ordNrandTid._1 match {
          case true =>{
            ordNr = ordNrandTid._2; TID = ordNrandTid._3; isOrdExist = true
             ele._2.foreach { artEntity =>
            artEntity.newOrdNr_=(ordNr)
         artEntity.newTid_=(TID)
            }
          }
          case false => {
            /** Get the TID  from the sequence  */
            TID = getTid(con)
            /** Get the Order Number  from the sequence  */
            ordNr = getOrdNr(con)
            log.debug("parentTID " + TID)
            log.debug("Order Number" + ordNr)

            // Assign the values and insert a record for each  header table 
            pstmt.setLong(1, TID) // ZB.TID
            pstmt.setLong(2, ordNr) // ZB.BESTELL_NR  		      
            pstmt.setDate(3, DateUtil.toSqlDate(ordEntity.delDay)) // ZB.LIEFER_DAT
            pstmt.setInt(4, ordGroupEntity.suppNo) // ZB.LIEF_NR
            pstmt.setInt(5, ordEntity.dcNo) // ZB.LAGER_LIEF_NR
            pstmt.setInt(6, filterEnty.get.puarId)
            pstmt.setLong(7, ordEntity.projectId) //zb_bestellung.projekt_xd_id	  		      
            pstmt.setInt(8, getProjectVlXdId(ordEntity.projectId, con)) //zb_bestellung.projekt_vl_xd_id
            //To set the maintenance fields 
            pstmt.setString(9, filterEnty.get.loggedInUserID)
            pstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmt.setString(11, filterEnty.get.loggedInUserID)
            pstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))
            
           
            val flag=pstmt.executeUpdate()
            //To execute the query to insert a record
            isOrdExist = (flag > 0)

          }
        }
       if (isOrdExist && TID != -1 && ordNr != -1) {
          /*
 		   * Insert or update the articles into zb_lief_bestellung table
		   */
          val result=insertArticleRecords(TID, ordNr, ele._2, con)
          
        }
       newStockOrders.+= (transormToNewStockOrder(TID,ordNr,ordGroupEntity.suppNo,ordEntity))
      })

    } catch {
      case sqlE: SQLException => {
        log.error("createStockOrder is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("createStockOrder is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
	    log.info(s"${RootAppConstants.TRANS_END} OMSO createStockOrder process ended.")
      if (pstmt != null) pstmt.close()
      if (ordNrTidPstmt != null) ordNrTidPstmt.close()
      if(con!=null)con.close()
    } //end of try
    newStockOrders
  } //end of insertHeaderTabRecord
  
  
  
  def transormToNewStockOrder(tid:Long,ordNr:Long,SuppNo:Int,ordEntity:OMSOOrderEntity):OMSOOrderEntity={
               
    val neworder = OMSOOrderEntity(ordNr.toInt,ordEntity.ordType,ordEntity.ordDay,ordEntity.delDay,SuppNo,"",ordEntity.dcNo,tid.toInt,ordEntity.projectId,"NEW",false)
  neworder
  }
  /**
   * To get the sales line id by giving project ID
   */
  def getProjectVlXdId(projXdId: Long, con: Connection): Int = {
    var result: Int = -1
    try {
      val pstmt = con.prepareStatement(sqlToFetchProjVlXdId)
      pstmt.setLong(1, projXdId)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("PROJEKT_VL_XD_ID")
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Getting the project vl xd id failed for ga given proj xd id:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting the project vl xd id failed for ga given proj xd id:", e)
        throw e
      }
    } finally {
    } //end of try
    result
  } //end of getProjectVlXdId Id

  /*
  * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
  */
  def isRecExists(parentTID: Long, ordId: Long, art: OMSOArticleEntity, con: Connection): Boolean = {
    var result = false;
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(isRecExistQuery)
        pstmt.setLong(1, parentTID)
        pstmt.setLong(2, ordId)
        pstmt.setInt(3, art.art)
        pstmt.setInt(4, art.variant)
        pstmt.setInt(5, art.gebi)

        var rs = pstmt.executeQuery()
        while (rs.next()) {
          val cnt = rs.getInt("cnt")
          if (cnt > 0) result = true
        } //end of while	
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("isRecExists is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("isRecExists is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of isRecExists



  /**
   * To insert or update the article record into child table ZB_LIEF_BESTELLUNG.
   */
  def insertArticleRecords(TID: Long, ordNr: Long, lbOIEnty: ListBuffer[OMSOArticleEntity], con: Connection): Int = {
    var result = 0
    var insertOrdArtRecQuery = ""
    var inserOrdArtPstmt: PreparedStatement = null
    var updArtPstmt: PreparedStatement = null

    try {

      /* Get the required insert query to insert records in zb_lief_bestellung 
			 * This table contains the article info , bestell_menge and price info
			 * */

      insertOrdArtRecQuery = getInsertZLBTabQuery
      inserOrdArtPstmt = con.prepareStatement(insertOrdArtRecQuery)

     updArtPstmt = con.prepareStatement(updateQuery)

      log.debug(" getInsertZLBTabQuery:" + insertOrdArtRecQuery)
      log.debug(" updateQuery:" + updateQuery)

      /*
 		   * Looping each article and inserting into zb_lief_bestellung table
		   */
      lbOIEnty.foreach(artEntity => {
        /*
		         * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
		         * if exists update the existing record else insert the new record.
		         */
        val isArtRecExists = isRecExists(TID, ordNr, artEntity, con)
        
        val ordQty = artEntity._ordQty//UFMUtils.getRounded2MOQWithFactor(artEntity.ordQty, artEntity.suppMoq, artEntity.suppOrdFactor)
        artEntity.newOrdNr_=(ordNr)
         artEntity.newTid_=(TID)
        isArtRecExists match {
          case true => {
            /*
				   * Updating the order qty and price
				   */
            updArtPstmt.setFloat(1, ordQty) // quantity update 
            

            /* To set the maintenance fields */
            updArtPstmt.setString(2, filterEnty.get.loggedInUserID)
            updArtPstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*
				   * where Clause 
				   */
            updArtPstmt.setInt(4, artEntity.art)
            updArtPstmt.setInt(5, artEntity.variant)
            updArtPstmt.setInt(6, artEntity.gebi)
            updArtPstmt.setLong(7, TID)

            /* To execute the query to update a record*/
            result = updArtPstmt.executeUpdate()
          }
          case false => {
            /*
			    * If article is not added then only add the article for the same group of assorment,supp,dc,delday   
			    */
            inserOrdArtPstmt.setLong(1, TID)
            inserOrdArtPstmt.setLong(2, ordNr)
            inserOrdArtPstmt.setInt(3, artEntity.art)
            inserOrdArtPstmt.setInt(4, artEntity.variant)
            inserOrdArtPstmt.setInt(5, artEntity.gebi)
            inserOrdArtPstmt.setInt(6, artEntity.subSys)
            inserOrdArtPstmt.setFloat(7, ordQty) // bestell_menge
            inserOrdArtPstmt.setObject(8, null)
         

            /* To set the maintenance fields */
            inserOrdArtPstmt.setString(9, filterEnty.get.loggedInUserID)
            inserOrdArtPstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
            inserOrdArtPstmt.setString(11, filterEnty.get.loggedInUserID)
            inserOrdArtPstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))
            inserOrdArtPstmt.setInt(13, artEntity.projArtId)

            inserOrdArtPstmt.addBatch()

          }
        }
        inserOrdArtPstmt.executeBatch()
      })

    } catch {
      case sqlE: SQLException => {
        log.error("insertArticleRecords operation is failed: ", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertArticleRecords operation is failed: ", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (inserOrdArtPstmt != null) inserOrdArtPstmt.close()
      if (updArtPstmt != null) updArtPstmt.close()
    } //end of try
    result
  } //end of insertHeaderTabRecord


   /**
   * Generate TID  for the table ZB_BESTELLUNG
   */
  def getTid(con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(newTIDQuery)
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("tid")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getTid is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getTid is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    } //end of try
    seq
  } //end of getTid

  /**
   * Generate new order number
   */
  def getOrdNr(con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(newOrdNrQuery)
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("ordNr")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdNr is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrdNr is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    } //end of try
    seq
  } //end of getOrdNr

  
  /**
   * Generate new order number
   */
  def getSuppNr(lbOrders:ListBuffer[OMSOOrderEntity],con: Connection): Long = {
    var seq: Int = -1;
    var pstmt: PreparedStatement = null
    
      
     lbOrders.foreach(ordEle => {
      ordEle.articles.filter (_.newOrdNr>0).foreach(artEle => {
      
        
        try{
          
          if (con != null) {
        pstmt = con.prepareStatement(suppQry)
        pstmt.setLong(1,artEle.newOrdNr)
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getInt("lief_nr")
        
        artEle.suppNo_=(seq)
        
        if (rs != null) rs.close()
      }
          
        }catch {
      case sqlE: SQLException => {
        log.error("getOrdNr is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrdNr is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    } //end of try
      
     }
     )
     })
     1
  } //end of getOrdNr
    /**Get EksgId by using puar */
  def getEksgId(puar: Int,con:Connection): Int = {
    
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

   
  def doupdateNewStocOrder(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection):Int={ 
	log.info(s"${RootAppConstants.TRANS_BEGIN} doupdateNewStocOrder OMSO process started.")
     var result = 0
     var pstmtOrdChild: PreparedStatement = null    
     try{
     pstmtOrdChild = con.prepareStatement(updQry4StocOrd) //zb_lief_bestellung
     val updateArtList = ordEnt.articles.filter(ele => ele.suppNo!=0)     
     updateArtList.foreach{  artEle=>
     pstmtOrdChild.setLong(1, artEle.newOrdNr)
      /* To set the auditing fields */
     pstmtOrdChild.setString(2, filter.get.loggedInUserID)
     pstmtOrdChild.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

     /* where Clause  */
     pstmtOrdChild.setLong(4, ordEnt.ordNo)
     pstmtOrdChild.setInt(5, artEle.projArtId)
     pstmtOrdChild.addBatch()
     }
     pstmtOrdChild.executeBatch()
     }catch {
      case sqlE: SQLException => {
        log.error("doupdateNewStocOrder() SQL operation is failed: " ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doupdateNewStocOrder() operation is failed: " ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
	  log.info(s"${RootAppConstants.TRANS_END} doupdateNewStocOrder OMSO process ended.")
      if (pstmtOrdChild != null) pstmtOrdChild.close()

    } //end of try

    result
  }
  
  
  /*To get STOC_FULLTEXT status */
  def getsortFullText(artNr:Int,varNr:Int): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      getsortTextFull()
      getLangProcTemp()
      if(getsortTextFull()!="" && getLangProcTemp() != ""){
      var sortFullTextQueryforStoc="SELECT "+getsortTextFull()+" FROM ma_hier_var_prs_txt_dat WHERE "+getLangProcTemp()+sortFullTextQuery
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
  def getsortTextFull(): String = {
      var fulltextStr=RootApp.sortFullTextCheck(filterEntity)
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
  def getLangProcTemp(): String = {
     
      var fulltextStr=RootApp.sortFullTextCheck(filterEntity)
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



  /*========================All Sql Queries ======================================= */

  /* Query to get the stock details of a DC */
  val qryForOrdHead = """
						  select 
							 zb.bestell_nr    			as ordNo
							,zb.bestell_dat   			as ordDay
							,zb.bestell_typ   			as ordType
							,zb.liefer_dat    			as delDay
							,zb.lief_nr       			as suppNo
		  					,zb.bestell_status 			as ordStatus
							,ll.match_name    			as suppName 
							,zb.lager_lief_nr 			as dcNo
							,zb.projekt_xd_id 			as projId
							,zb.tid          			as ord_tid
							,zlb.art_nr       			as artNo
							,zlb.var          			as varNo
							,zlb.gebi_nr      			as gebiNr
						    ,zlb.subsys_art_nr 			as subSysNo
							,zlb.liefer_menge    		as phyQty
                            ,zlb.bestell_menge   		as ordQty
							,zlb.verteilte_menge 		as distQty
							,zlb.ek_preis_eur  			as price
							,zlb.projektartikel_xd_id   as projArtId
		  					,zlb.artikel_status  		as articleStatus
		  					,zb.liefer_dat_letzt		as oldDelDay
                ,zb.vorbest_xd_id       as oldOrdNr
                ,nvl(zb.bestellung_xd_id,0) as wws_status_head
                ,nvl(zlb.bestellung_xd_id,0) as wws_status_child
                ,zlb.MARKT_BESTELL_ART_XD_ID  as newOrdNo
						from 
							 zb_bestellung  zb
							,zb_lief_bestellung zlb 
							,li_lieferant ll
						where 1               = 1 
						and   zb.tid          = zlb.tid
						and   zb.lief_nr      = ll.lief_nr
						--and   zb.bestell_status != '"""+RootAppConstants.STATUS_NEW+"""'
						--and   zlb.artikel_status  is not null 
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
            ,art.merchandiseGroup as merchandiseGroup
            ,art.sorten_text sorttext
            ,art.groessen_text sizetext
            ,art.kgpiece 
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
 val artSupMOQQuery = """
    
    select moq from zb_avg_supplier_moq where 1=1
    and  art_nr  = ?
		and  var     = ?
		and  gebi_nr = ?
		and  lief_nr = ?
    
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
    
    
    /* to check whether GI exists OR  not  */
val  qry2ChkGIExists = """
							select    count(*)  cnt
							from zb_bkz_verteilung 
							where 1=1
							and wa_menge is not null
							and tid_lief =? 
					"""   
  
  
  
    
    /* query for the distribution status information  */
def  qry2GetDistStatus(ordNrs:String)= """
						select    distinct status_export_mdls distStatus
            from zb_bestellung zb, zb_bkz_verteilung zbv 
						where 1=1
            and zb.tid = zbv.tid_lief
            and zb.bestell_nr in ("""+ordNrs+""") 
					"""    
  
  
  
/* to get number of distribution for the given order */
def  qry2GetDistDelDays(ordNrs:String) = """
							  select    distinct nvl(min(dist.liefer_dat),sysdate)   distDelDay
							from zb_bestellung dist , zb_bkz_verteilung  zbv ,zb_bestellung ord
							where 1=1 
							and dist.tid=zbv.tid
							and dist.bestell_typ in ( '""" + RootAppConstants.PRED_TYP + """' , '""" + RootAppConstants.BBST_TYP + """' ,'""" + RootAppConstants.STAS_TYP + """') 
							-- Need to uncomment below condition after changing of status UPD to PRE_DEL
							-- and zbv.status not  in ( 'DEL' , 'PRE_DEL' )
							and zbv.akt_menge_1 > 0
              and ord.tid = zbv.tid_lief
							and ord.bestell_nr in(""" +ordNrs+ """)  
							"""
  
 val qry2GetLinkedOrds = """
                 select  bestell_nr, tid, projekt_xd_id from zb_bestellung zb
                    where 1=1 
                    and zb.bestell_typ='STOC'
                    and zb.bestell_status <>'CLO'
                    and zb.bestell_nr=?
                    union
                    select  bestell_nr, tid, projekt_xd_id from zb_bestellung zb
                    where 1=1 
                    and zb.bestell_typ='STOC'
                    and zb.bestell_status <>'CLO'
                    and (   zb.vorbest_xd_id =? 
                           or zb.bestell_nr in ( select  vorbest_xd_id 
                                                 from zb_lief_bestellung zbi 
                                                 where 1=1
                                                and zb.bestell_typ='STOC'
                                                and zb.bestell_status <>'CLO'
                                                 and zbi.bestell_nr =? 
                                                 )       
                      )    
                    UNION
                    select  bestell_nr, tid, projekt_xd_id from zb_bestellung zb
                    where 1=1 
                    and zb.bestell_typ='STOC'
                    and zb.bestell_status <>'CLO'
                    and   zb.vorbest_xd_id in ( select  vorbest_xd_id
                                                from zb_lief_bestellung zbi 
                                                where 1=1 
                                                and zb.bestell_typ='STOC'
                                                and zb.bestell_status <>'CLO'
                                                and  zbi.bestell_nr =?                            
                                                )
    
     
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
      AND sperr.sperr_stat   <=2
      AND sperr.art_nr  =?
      AND sperr.var =?
      AND sperr.gebi_nr =?
    """
    result
  } //end of getArtDCSuppQryHead
  
  
     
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
  def getSuppFilterClauss = """ AND  trunc(?)  BETWEEN trunc(liallg.gueltig_ab) AND trunc(liallg.gueltig_bis)
                and to_number(lief.LIEF_NR) = ?
                AND  trunc(?)  BETWEEN trunc(sperr.gueltig_ab) AND trunc(sperr.gueltig_bis)""""
    
  def getTempAVGSuppQryWhereClause(suppNo: Int) = {
    if (suppNo != 0) "  and to_number(ma.LIEF_NR) in (" + suppNo + ") " else ""
  }
    
  def getArtSuppSerchQry(delDayFrom:Date,suppNo: Int,supName:String) = {
    var qry = if (suppNo != 0) getArtSuppQryHeadWhereClause(suppNo) else getArtSuppNameQryHeadWhereClause(supName) 
    qry += " AND ( (\'" + DateUtil.getQueryDate(delDayFrom) + "\')  BETWEEN trunc(liallg.gueltig_ab) AND trunc(liallg.gueltig_bis)) " 
    qry + getArtSuppQryGroupClause
    
  } // end getArtSuppSerchQry 
  
  
  
 def getArtSuppSerchQry4SuppExchange(delDayFrom:Date,suppNo: Int,supName:String) = {
    var qry = if (suppNo != 0) getArtSuppQryHeadWhereClause(suppNo) else  if (supName!=null &&(!supName.equals("")))getArtSuppNameQryHeadWhereClause(supName) else "And 1=1"
    qry += " AND ( (\'" + DateUtil.getQueryDate(delDayFrom) + "\')  BETWEEN trunc(liallg.gueltig_ab) AND trunc(liallg.gueltig_bis)) " 
    qry + getArtSuppQryGroupClause
    
  } // end getArtSuppSerchQry 
  

  def getArtSuppNameQryHeadWhereClause(supName:String) = { " and li.match_name LIKE '" + supName.trim() + "'" }
  
  
  
  def getArtSuppQryGroupClause = { " GROUP By li.lief_nr ,li.match_name,lief.art_nr ,lief.var ,lief.gebi_nr " }
  
def getArtSuppQryHeadWhereClause(suppNo: Int) = { " and to_number(lief.LIEF_NR) in (" + suppNo + ") " }


 
  def getInsertHeaderTabQuery: String = {
    var insertPredQuery = """
    	insert into ZB_BESTELLUNG(tid,                                                               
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
          EKSG_XD_ID,                                                                  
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
          LETZ_AEND_DAT 
		  
    	) values(
    	 ?			--  TID          1
        ,? 			--  BESTELL_NR   2                                                        
        ,'STOC'     --  BESTELL_TYP                                                         
        ,trunc(sysdate) --  BESTELL_DAT                                                        
        ,?          --  LIEFER_DAT   3                                                       
        ,null       --  ERSTE_ZWEITE_LIEF_KZ                                               
        ,?          --  LIEF_NR    4                                                     
        ,?          --  LAGER_LIEF_NR    5                                                  
        ,'INITIAL'  --  STATUS                                                             
        ,'NEW'       --  BESTELL_STATUS                                                     
        ,null       --  BESTELL_ART
        ,?          ---eksg_xd_id6
        ,?          --  PROJEKT_XD_ID    7                                                    
        ,?          --  PROJEKT_VL_XD_ID 8                                                       
        ,null       --  HIER_LFD    (store id)                                              
        ,null       --  HIER_LFD_VL                                                        
        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
        ,null       --  LIEFER_DAT_NAECHST                                                 
        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
        ,null       --  FAX_STATUS                                                         
        ,null       --  KOMMENTAR                                                          
        ,?          --  ERST_PERS_NR  9                                                       
        ,?          --  ERST_DAT      10                                                       
        ,?          --  AEND_PERS_NR  11                                                       
        ,?         --  LETZ_AEND_DAT 12
       
        )
     """
    insertPredQuery
  } //end of getInsertSTASQuery

  /**
   * Query to insert a new STOC order record into zb_lief_bestellung (  chiled  record)
   */
  def getInsertZLBTabQuery: String = {
    var insertPredQuery = """
				insert into zb_lief_bestellung                                  
				(                                                               
				TID                            ,                                
				BESTELL_NR                     ,                                
				BESTELL_TYP                    ,                                
				ART_NR                         ,                                
				VAR                            ,                                
				GEBI_NR                        ,                                
				SUBSYS_ART_NR                  ,                                
				SOLL_MENGE                     ,                                
				BESTELL_MENGE                  ,                                
				EK_PREIS_EUR                   ,                                
				EK_PREIS_UKZ                   ,                                
				EK_PREIS                       ,                                
				LIEFER_MENGE                   ,                                
				ERST_PERS_NR                   ,                                
				ERST_DAT                       ,                                
				AEND_PERS_NR                   ,                                
				LETZ_AEND_DAT                  ,                                
				VERTEILTE_MENGE                ,                                
				ARTIKEL_STATUS                 ,                                
				PERS_NR_SPERR                  ,                                
				BESTELL_MENGE_LETZT            ,                                
				EK_PREIS_EUR_LETZT             ,                                
				VORBEST_XD_ID                  ,                                
				VORBEST_ART_XD_ID              ,                                
				PROJEKTARTIKEL_XD_ID           ,                                
				MARKT_BEST_LIEF_XD_ID          ,                                
				MARKT_BESTELL_ART_XD_ID        ,                                
				MARKT_BEST_LIEF_ART_XD_ID      ,                                
				MARKT_BESTELL_ART_LIEF_XD_ID   ,                                
				BESTELLUNG_XD_ID                                               
				)                                                               
				values                                                          
				(                                                               
					 ?									---TID          1                          
					,?									---BESTELL_NR   2                          
					,'STOC'	  					        ---BESTELL_TYP                    
					,?									---ART_NR      3                            
					,?									---VAR          4                          
					,?									---GEBI_NR       5                          
					,?									---SUBSYS_ART_NR   6                       
					,null			  				    ---SOLL_MENGE                             
				    ,?									---BESTELL_MENGE   7                     
					,?									---EK_PREIS_EUR     8                      
				    ,null								---EK_PREIS_UKZ                         
					,null								---EK_PREIS                               
				    ,null								---LIEFER_MENGE                         
					,?									---ERST_PERS_NR    9                       
					,?									---ERST_DAT         10                      
					,?									---AEND_PERS_NR       11                    
					,?									---LETZ_AEND_DAT       12                   
					,0								    ---VERTEILTE_MENGE                        
					,null								---ARTIKEL_STATUS                         
					,null								---PERS_NR_SPERR                          
					,null								---BESTELL_MENGE_LETZT                    
					,null								---EK_PREIS_EUR_LETZT                     
					,null								---VORBEST_XD_ID                          
					,null								---VORBEST_ART_XD_ID                      
					,?   								---PROJEKTARTIKEL_XD_ID 13                  
					,null								---MARKT_BEST_LIEF_XD_ID                  
					,null								---MARKT_BESTELL_ART_XD_ID                
					,null								---MARKT_BEST_LIEF_ART_XD_ID              
					,null								---MARKT_BESTELL_ART_LIEF_XD_ID           
					,null								---BESTELLUNG_XD_ID                       
				                                                                
				)                                                               
    	"""
    insertPredQuery
  } //end of getInsertSTASQuery

  /*
  * update query for the price and qty on ZB_LIEF_BESTELLUNG table based on the given  articles id  
  */
  var updateQuery = """ 
	   			update zb_lief_bestellung set bestell_menge = ?  ,aend_pers_nr = ?, letz_aend_dat=?  where art_nr = ? and var = ? and gebi_nr = ? and tid = ? 
	   			"""

  /* Query to get the TID of ZB_BESTELLUNG table*/
  var newTIDQuery = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"

  /* Query to get the NEW ORDER NUMBER . the -1 is done to avoid any duplication from the legacy sequence generation. refer to : generateUniqueOrderNumber() */
  var newOrdNrQuery = "  select HBJ_SEQ02.nextval + (c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 )-1) ordNr from dual"
  
  var suppQry=" select lief_nr from zb_bestellung where bestell_nr=  ?"

  /*
   * This query used to check  for the existing orders with temp table.
   */
  var OrdNrTidQuery = """
	    		select bestell_nr  as ordNr
             ,tid         as tid
          from zb_bestellung 
          where  bestell_typ    ='STOC'
          and    bestell_status = 'NEW'
          and    lief_nr        = ?
          and    lager_lief_nr  = ?
          and    liefer_dat     = ?
          and    projekt_xd_id  = ?
	 	"""

 
 
 /* Query to get the sales line id by giving the sales line number */
  var sqlToFetchProjVlXdId = """
	    select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
		where b.PROJEKT_XD_ID = ?
		and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
		and b.status != 'CLO' 
	  """

  var isRecExistQuery: String = """
						select count(*) as cnt  from zb_lief_bestellung zlb
						where  zlb.tid        = ? 
						and    zlb.bestell_nr = ?
						and    zlb.art_nr     = ?
						and    zlb.var        = ?
						and    zlb.gebi_nr    = ?

  			"""
 
  
  val updQry4StocOrd="""
    
    update zb_lief_bestellung set 
		   									MARKT_BESTELL_ART_XD_ID = ?
		   									,aend_pers_nr  = ?
                        ,letz_aend_dat = ?
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
		   			and  projektartikel_xd_id = ?  
    """
  
  
}//end of class.