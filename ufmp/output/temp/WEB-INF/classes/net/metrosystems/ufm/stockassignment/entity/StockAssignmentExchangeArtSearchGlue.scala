package net.metrosystems.ufm.stockassignment.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet
import net.metrosystems.base.web.RootApp
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import java.sql.Date
import java.sql.SQLException
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.CallableStatement
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger
import StockAssignmentExchangeArtSearchGlue.log
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.DateUtil._

object StockAssignmentExchangeArtSearchGlue {
	val log = UFMLogger.namedLog(classOf[StockAssignmentExchangeArtSearchGlue].getCanonicalName())	
}

class StockAssignmentExchangeArtSearchGlue extends DBGlue[StockAssignExchangeArtFlatEntity] {
  
  //var for validation
  var valartnr=""
  var valdesc=""
  var valvarno = ""
  
  log.debug("call StockAssignmentExchangeArtSearchGlue")
  
  def defaultMapping = (rs: ResultSet) => new StockAssignExchangeArtFlatEntity(
		  													rs.getInt("artNr")
	  														,rs.getInt("varNr")
	  														,rs.getInt("gebiNr")
	  														,rs.getInt("dcNr")
	  														,rs.getInt("stHierLfd")
	  														
	  														)
  
  def load(id: Int) = _load("", List(id)).head  
  def save() = {}
  def save(entitiy: StockAssignExchangeArtFlatEntity) = {}
  def update(entity: StockAssignExchangeArtFlatEntity) = {}
  val artGlue = new StockAssignmentArticleGlue()
  def loadAll() = _load("",Nil)
  
 def getExchangeArticles(params: StockAssignSelectedEntity = null, artNr:String, artDesc:String,varNr:String, sgNr:String,merchGrp:String, isAutoArtExchange: Boolean = false): ListBuffer[StockAssignExchangeArtEntity] = {
   log.info(s"${RootAppConstants.TRANS_BEGIN} STAS getExchangeArticles process started.")

        var hmExArtEntities     = new ListBuffer[StockAssignExchangeArtEntity]
        var dcStLiExistsLb     = new ListBuffer[StockAssignExchangeArtEntity]
        var dcStLiNotExistsLb  = new ListBuffer[StockAssignExchangeArtEntity]
        
        var hmFilterdArtMD      = new HashMap[ArtVarGeb, ArticleInfoEntity]
    	val con = RootApp.datasource.getConnection()
    	var articleMD     = new scala.collection.immutable.HashMap[ArtVarGeb,ArticleInfoEntity]
    	
    try {
    		con.setAutoCommit(false)
	 	   /*
		   * Get the In Memory Article Information
		   */
    		try {
          /* Article master  data Refresh is skipping after De performance issue in STAS*/
    			 articleMD = RootApp.proxyMD.getArticleInfoMap(params.orderDay,null,null,false)
    			 /*articleMD.foreach(ele=>{
    			   log.debug(" artnr:"+ele._2.artno + " varNr:"+ele._2.varno + " gebiNr:"+ele._2.gbno + " projId"+ele._2.projId)
    			 })*/
    			}catch {
		 		case e:Exception => {
				throw new Exception ("  In memory data not loaded.Please contact Administrator...")
		 		}
    		}

    					    /*Get the filtered Articles from the Master Data cache Object*/ 
		 	hmFilterdArtMD =  getFilterArticleInfo(params, articleMD,artNr,artDesc,varNr,sgNr,merchGrp)     //return HashMap of [ArtVarGeb,ArticleInfoEntity]
		 	
		 	log.debug("==============================================================================")		 	
		 	log.debug(" In Memory Article  size:"+hmFilterdArtMD.toList.size)
		 	log.debug("==============================================================================")

		 	/*Get the stock order artikel entities as hash map*/
		 	if (hmFilterdArtMD.size > 0 ) hmExArtEntities = getExArtEntities(params,hmFilterdArtMD)
		 	
		 	
		 	if(hmExArtEntities.size >0 ) hmExArtEntities = buildExistsArtDCStRelation(hmExArtEntities,params,con)
		 	
		 	hmExArtEntities.foreach(ele => {
		 	  log.debug(" artnr:"+ele.art_no +" dcNr:"+ele.dcEntity.dcNr)
		 	  ele.dcEntity.stEntities.foreach(stEle => {log.debug(" store:"+stEle.hierLFD)})
		 	  
		 	})
		 	
		 	dcStLiExistsLb = hmExArtEntities.filter(artEle=> ( artEle.dcEntity.dcNr != -1 && (!artEle.dcEntity.stEntities.isEmpty) ) )
		 	dcStLiNotExistsLb = hmExArtEntities.filterNot(artEle=> ( artEle.dcEntity.dcNr != -1 && (!artEle.dcEntity.stEntities.isEmpty) ) )
		 	
		 	
		 	/*building art and dc relation from ART-DC-Store relation "IN MEMORY " */
		 	if(dcStLiNotExistsLb.size >0 ) dcStLiNotExistsLb = getDCInfo(dcStLiNotExistsLb,params)
		 	
		 	/*building art , dc and store   relation from ART-DC-Store relation "IN MEMORY " */
		 	if(dcStLiNotExistsLb.size >0 ) dcStLiNotExistsLb = setStoreListToDC(dcStLiNotExistsLb,params)

		 	/*append prepared article from ART-DC-Store relation article to the DB list*/
		 	dcStLiExistsLb.appendAll(dcStLiNotExistsLb)

		 	/*
		 	 * update moq and factor for the DC and article
		 	 */
		 	log.debug("Start setMOQAndFactor ...Call=>"+dcStLiExistsLb.size)

		 	if (dcStLiExistsLb.size > 0 )setMOQAndFactor( dcStLiExistsLb,con )

		 	log.debug("End setMOQAndFactor ...  Call=>")			 	
		 	

		 	/*set rem.qty artciles at DG level*/
		 	if(dcStLiExistsLb.size >0 )setToalRemQty(dcStLiExistsLb,con,params)

		 	
		 	/*QC21577: show the  store wish */
		 	if (dcStLiExistsLb.size > 0 ) setStWish(dcStLiExistsLb,params,con, isAutoArtExchange)	
      
      if(dcStLiExistsLb.size>0){
       dcStLiExistsLb.map(ele => {
         ele.kgPiece = articleMD.get(ele.avg).get.kgpiece
       }) 
      }
      
       var listmap = dcStLiExistsLb.groupBy(_.avg) 
      
      val artStr = dcStLiExistsLb.map(_.art_no).mkString(",")
      log.debug(" artStr 1:- "+artStr)
      
      var totalOrdLi: ListBuffer[StockOrderEntity] = new ListBuffer[StockOrderEntity]()
      var artAllOrderList = {
        if (params != null) {
          totalOrdLi = getAllStockOrdersListForArt(toSqlDate(params.orderDay), params.projektID, toSqlDate(params.deliveryDaySID), params, con,isAutoArtExchange,artStr)
        }
        totalOrdLi.groupBy(_.avg)
      }
      
      if (dcStLiExistsLb.size > 0) {
        dcStLiExistsLb.foreach(ele => {
          val artStocDetails = artAllOrderList.getOrElse(ele.avg, ListBuffer())
          ele.artStockOrds.clear()
          if(artStocDetails.size>0)
          {
          ele.artStockOrds.++=(artStocDetails)
          }
        })
      }
		 	
		 	//debugInfo(hmExArtEntities)
		 	
	  		/* Commit the total transaction */
			con.commit()    		
		} catch {			
			case e:Exception => {
				log.error("getStkOrdEntities operation of Articles is failed:" ,e)
				con.rollback()
				throw e
			}
		} finally {			
			/* do finally operations */
			if (con != null) con.close()
      log.info(s"${RootAppConstants.TRANS_END} STAS getExchangeArticles  process ended.")
		}//end of try
	 
	dcStLiExistsLb
 }//end of getExchangeArticles
  
  
  def getBBDQuery (sgNo:String, artNo:String , selDC:String) ={
    var resultQuery =""
    val quertTofetchArts = "select sgnr,art_nr,var,gebi_nr,dcnr,(bbd_qty_box-dist_qty_box) as bbd_qty,bbd_date,dist_Qty_box from zb_bbd_autoavg_exchange"
    if(sgNo != null && !(sgNo.trim().equals(""))){
      resultQuery = quertTofetchArts + " where sgnr =? and BESTELL_DAT = trunc(sysdate)" 
    }
    else if(artNo != null && !(artNo.trim().equals(""))){
      resultQuery = quertTofetchArts + " where art_nr =? and  BESTELL_DAT = trunc(sysdate)" 
    }
    if(selDC != null && selDC.nonEmpty) { resultQuery= resultQuery + "and dcnr = ?" }
   resultQuery  
  }

  /**
   * To get getBBDArtList for given CFA number/ Art number
   *
   */
  def getBBDArtList(params: StockAssignSelectedEntity ,sgNo: String, artNo: String): List[BBDArtEntity] = {
    var result = new ListBuffer[BBDArtEntity]()
	var pstmt: PreparedStatement = null

    val con = RootApp.datasource.getConnection()
    try {

      pstmt = con.prepareStatement(getBBDQuery(sgNo, artNo, params.selDC))

      if (sgNo != null && !(sgNo.trim().equals(""))) {
        pstmt.setString(1, sgNo)
      } else if(artNo != null && !(artNo.trim().equals(""))) {
        pstmt.setString(1, artNo)
      }
       if(params.selDC != null && params.selDC.nonEmpty) pstmt.setString(2, params.selDC)
      /* Execute the query and get the result */
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        val bbdEntity = BBDArtEntity(rs.getInt("sgnr"), rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr"), rs.getInt("dcnr"), rs.getFloat("bbd_qty"), rs.getFloat("dist_Qty_box"),rs.getDate("bbd_date"))

        result.append(bbdEntity)
        
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getBBDArtListForCFA is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getBBDArtListForCFA is failed:", e)
        throw e
      }
    } finally {
	  if(pstmt!=null) pstmt.close()
      if (con != null) con.close()
    } //end of try

    result.toList
  } //end of getBBDArtList
  
  
  def getBBDExchangeArticles(params: StockAssignSelectedEntity = null, artNr:String, artDesc:String,varNr:String, sgNr:String,merchGrp:String, isAutoArtExchange: Boolean = false, isFromBBD: Boolean = false, bbdArtList: List[BBDArtEntity]): ListBuffer[StockAssignExchangeArtEntity] = {
   log.info(s"${RootAppConstants.TRANS_BEGIN} STAS getExchangeArticles process started.")

        var hmExArtEntities     = new ListBuffer[StockAssignExchangeArtEntity]
        var dcStLiExistsLb     = new ListBuffer[StockAssignExchangeArtEntity]
        var dcStLiNotExistsLb  = new ListBuffer[StockAssignExchangeArtEntity]
        
        var hmFilterdArtMD      = new HashMap[ArtVarGeb, ArticleInfoEntity]
    	val con = RootApp.datasource.getConnection()
    	var articleMD     = new scala.collection.immutable.HashMap[ArtVarGeb,ArticleInfoEntity]
      var bbdFiltertedList = ListBuffer[BBDArtEntity]()
      var finalTargetArtList =  ListBuffer[StockAssignExchangeArtEntity]()
      bbdArtList.groupBy(_.avg).foreach(ele =>{ 
        bbdFiltertedList.append(ele._2.head)
      })
      
    	
    try {
    		con.setAutoCommit(false)
	 	   /*
		   * Get the In Memory Article Information
		   */
    		try {
          /* Article master  data Refresh is skipping after De performance issue in STAS*/
    			 articleMD = RootApp.proxyMD.getArticleInfoMap(params.orderDay,null,null,false)
    			 /*articleMD.foreach(ele=>{
    			   log.debug(" artnr:"+ele._2.artno + " varNr:"+ele._2.varno + " gebiNr:"+ele._2.gbno + " projId"+ele._2.projId)
    			 })*/
    			}catch {
		 		case e:Exception => {
				throw new Exception ("  In memory data not loaded.Please contact Administrator...")
		 		}
    		}

    					    /*Get the filtered Articles from the Master Data cache Object*/ 
		 	hmFilterdArtMD =  getFilterArticleInfo(params, articleMD,artNr,artDesc,varNr,sgNr,merchGrp)     //return HashMap of [ArtVarGeb,ArticleInfoEntity]
		 	
		 	log.debug("==============================================================================")		 	
		 	log.debug(" In Memory Article  size:"+hmFilterdArtMD.toList.size)
		 	log.debug("==============================================================================")

		 	/*Get the stock order artikel entities as hash map*/
		 	if (bbdFiltertedList.size > 0 ) hmExArtEntities = getBBDExArtEntities(params,hmFilterdArtMD,bbdFiltertedList.toList)
		 	
		 	
		 	if(hmExArtEntities.size >0 ) hmExArtEntities = buildExistsArtDCStRelation(hmExArtEntities,params,con)
		 	
		 	hmExArtEntities.foreach(ele => {
		 	  log.debug(" artnr:"+ele.art_no +" dcNr:"+ele.dcEntity.dcNr)
		 	  ele.dcEntity.stEntities.foreach(stEle => {log.debug(" store:"+stEle.hierLFD)})
		 	  
		 	})
		 	
		 	dcStLiExistsLb = hmExArtEntities.filter(artEle=> ( artEle.dcEntity.dcNr != -1 && (!artEle.dcEntity.stEntities.isEmpty) ) )
		 	dcStLiNotExistsLb = hmExArtEntities.filterNot(artEle=> ( artEle.dcEntity.dcNr != -1 && (!artEle.dcEntity.stEntities.isEmpty) ) )
		 	
		 	
		 	/*building art and dc relation from ART-DC-Store relation "IN MEMORY " */
		 	if(dcStLiNotExistsLb.size >0 ) dcStLiNotExistsLb = getDCInfo(dcStLiNotExistsLb,params)
		 	
		 	/*building art , dc and store   relation from ART-DC-Store relation "IN MEMORY " */
		 	if(dcStLiNotExistsLb.size >0 ) dcStLiNotExistsLb = setStoreListToDC(dcStLiNotExistsLb,params)

		 	/*append prepared article from ART-DC-Store relation article to the DB list*/
		 	dcStLiExistsLb.appendAll(dcStLiNotExistsLb)

		 	/*
		 	 * update moq and factor for the DC and article
		 	 */
		 	log.debug("Start setMOQAndFactor ...Call=>"+dcStLiExistsLb.size)

		 	if (dcStLiExistsLb.size > 0 )setMOQAndFactor( dcStLiExistsLb,con )

		 	log.debug("End setMOQAndFactor ...  Call=>")			 	
		 	

		 	/*set rem.qty artciles at DG level*/
		 	if(dcStLiExistsLb.size >0 )setToalRemQty(dcStLiExistsLb,con,params,isFromBBD)
		 	
		  /*set MDLS stock .qty artciles at DG level*/
		 	if(dcStLiExistsLb.size >0 )setUFMStockQty(dcStLiExistsLb,con,params,isFromBBD)
		 		

		 	
		 	/*QC21577: show the  store wish */
		 	if (dcStLiExistsLb.size > 0 ) setStWish(dcStLiExistsLb,params,con, isAutoArtExchange)

		 	/* setting bbd qty and bbd date to the final list after adding Dc and Store list */
      bbdArtList.foreach(bbdEle => {
        dcStLiExistsLb.foreach(finalele => {
          println ("bbd ele" +bbdEle.avg +"--" +bbdEle.dcNo +"finalele" + finalele.avg + "--" + finalele.dcEntity.dcNr )
          if (finalele.art_no==bbdEle.artNr && finalele.varnr==bbdEle.varNr && finalele.gebi_nr==bbdEle.gebiNr && finalele.dcEntity.dcNr == bbdEle.dcNo) {
            val enty = StockAssignExchangeArtEntity(finalele.sortGrpNr,finalele.art_no,finalele.art_bez,finalele.sorten_text,if(artGlue.getsortFullText(finalele.art_no, finalele.varnr,params)!=null) artGlue.getsortFullText(finalele.art_no, finalele.varnr,params) else "",finalele.varnr,finalele.gebi_nr,finalele.subsysNumber,finalele.sizeText,finalele.contentBuyingBundle,finalele.dcmoq,
                finalele.dcMoqFactor,finalele.availableStock,finalele.allocatedStock,finalele.selected,finalele.dcEntity,finalele.hierLFD)
            enty.bbdQty = bbdEle.bbdQty
            enty.dist_Qty = bbdEle.distQty
            enty.bbdDate = bbdEle.bbdDate
            enty.ufmStock = finalele.ufmStock
            finalTargetArtList.append(enty)

            
          }

        })
      })
      
		 	
		 	//debugInfo(hmExArtEntities)
		 	
	  		/* Commit the total transaction */
			con.commit()    		
		} catch {			
			case e:Exception => {
				log.error("getStkOrdEntities operation of Articles is failed:" ,e)
				con.rollback()
				throw e
			}
		} finally {			
			/* do finally operations */
			if (con != null) con.close()
      log.info(s"${RootAppConstants.TRANS_END} STAS getExchangeArticles  process ended.")
		}//end of try
	 
	finalTargetArtList
 }//end of getExchangeArticles  
  
  val dcFunc = (omfEnty: StockAssignExchangeArtFlatEntity) => EXDCEntity(omfEnty.art_no,omfEnty.varnr,omfEnty.gebi_nr,omfEnty.dcNr)

  val omStFunc = (omfEnty: StockAssignExchangeArtFlatEntity) => EXStoreEntity(omfEnty.stHiefLfd)
  val dcWithStFunc = (dcEnty: EXDCEntity, liFlatEnty: List[StockAssignExchangeArtFlatEntity]) => {
    dcEnty.stEntities_=(ListBuffer().++=:(liFlatEnty.map(omStFunc(_))))
    dcEnty
  }

  /*set the store wish for the excahngeable article from zb_bkz_verteilung table */
  def setStWish(lbExArt: ListBuffer[StockAssignExchangeArtEntity], params: StockAssignSelectedEntity = null, con: Connection, isAutoArtExchange: Boolean = false): Unit = {
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(getQuery(params, isAutoArtExchange).toString())
      /* To set parameters to prepared statement of the where clause based on the selected filter values */
      setParamToPstmt(pstmt,params)
      /* ufm 490 changes */
      val storeWish = getStWish(con, pstmt)
      val artList =storeWish.groupBy(ele => (ele._1,ele._2,ele._3,ele._5))
      lbExArt.foreach(artEle => {
        artList.contains(artEle.art_no,artEle.varnr,artEle.gebi_nr,artEle.dcEntity.dcNr) match{
        case true =>{
         val storeWish = artList.get(artEle.art_no,artEle.varnr,artEle.gebi_nr,artEle.dcEntity.dcNr).get.head._4
           artEle.stWish_=(storeWish)
        }
        case _ => //nothing
      }
       
      }) // end of article loop 
    } catch {
      case sqlE: SQLException => {
        log.error("  setStWish ()   failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("  setStWish ()   failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    }
  } // end of setStWish
  
  /*get the store wish for the given articles */
  private def getStWish(con: Connection, pStmt: PreparedStatement): ListBuffer[(Int,Int,Int,Float,Int)] = {
    var articleStorwishList = ListBuffer[(Int,Int,Int,Float,Int)]()
    var rs: java.sql.ResultSet = null
    try {
      rs = pStmt.executeQuery()
      while (rs.next()) {
        articleStorwishList.+=((rs.getInt("ART_NR"),rs.getInt("VAR"),rs.getInt("GEBI_NR"),rs.getFloat("totalStWish"),rs.getInt("dc")))
        
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getStWish() falied " ,e)
        throw e
    } finally {
      if (rs != null) rs.close()
    }
    articleStorwishList
  } // end of setStWish

  def getQuery(params: StockAssignSelectedEntity, isAutoArtExchange: Boolean = false): String = {
    var resultQuery = ""
    if(params.sgNo != null && !(params.sgNo.trim().equals(""))){
      resultQuery = qry4Stwish + params.getParamWhereClauseForArtExchange() +  " ) group by dc,art_nr, var, gebi_nr"
    }else{
      resultQuery = qry4StwishforNonSGsearch + params.getParamWhereClauseForArtExchange(params.artNo,isAutoArtExchange=isAutoArtExchange) +  " ) group by dc,art_nr, var, gebi_nr"
    }
      
    
    log.debug(" getQuery()=> resultQuery:"+resultQuery)    			  
    resultQuery
  }//end of getQuery
  
   /**
    * check the  DC's and its store in the DB [prepared by " NIGHT RUN " ],If exist in the DB build the each DC and it's store list and attach to the article 
    */
  def buildExistsArtDCStRelation(lbExArt: ListBuffer[StockAssignExchangeArtEntity], filter: StockAssignSelectedEntity, con: Connection): ListBuffer[StockAssignExchangeArtEntity] = {
    var resultLb = new ListBuffer[StockAssignExchangeArtEntity]
    var prst: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    
    var prstIns: PreparedStatement = null
    try {
      /* ufm 490 changes */
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
      lbExArt.foreach(ele => {
        prstIns.setInt(1, ele.art_no)
        prstIns.setInt(2, ele.varnr)
        prstIns.setInt(3, ele.gebi_nr)
        prstIns.addBatch()
      }) // end of foreach loop
      prstIns.executeBatch()
      
      val qry = qry4ArtDCStRelation + filter.getParamWhereClause()
      prst = con.prepareStatement(qry)
      val qry4Exp = qry4ArtDCStRelation + filter.getParamWhereClause() 
      log.debug(" buildExistsArtDCStRelation() qry4Exp:=>" + qry4Exp)
      var flatLb = List[StockAssignExchangeArtFlatEntity]()
      
      setParamToPstmt(prst, filter)
      rs = prst.executeQuery()
       while (rs.next) {
         
        val resultEnty = new StockAssignExchangeArtFlatEntity(
                                rs.getInt("artNr")
                                ,rs.getInt("varNr")
                                ,rs.getInt("gebiNr")
                                ,rs.getInt("dcNr")
                                ,rs.getInt("stHierLfd")
                                
                                )
      flatLb = flatLb.+:(resultEnty)
       }
      
      var lbdc = new ListBuffer[EXDCEntity]
      lbdc = ListBuffer().++=:(flatLb.groupBy(dcFunc).map(ele => dcWithStFunc(ele._1, ele._2)).toList)
      val lbdcArtList = lbdc.groupBy { ele => (ele.artNr,ele.varNr,ele.gebiNr )}
       
      lbExArt.foreach(artEle => {
       (!lbdcArtList.isEmpty && lbdcArtList.contains(artEle.art_no,artEle.varnr,artEle.gebi_nr)) match {
          /* attached the each DC and it's store to the Article */
          case true => {
            val artLevlDcList =  lbdcArtList.get(artEle.art_no,artEle.varnr,artEle.gebi_nr).get
            artLevlDcList.foreach(ele => {
              /*preparing article with article ,DC and store info*/
              var exEntity = StockAssignExchangeArtEntity(
                artEle.sortGrpNr, artEle.art_no, artEle.art_bez, artEle.sorten_text, if(artGlue.getsortFullText(artEle.art_no, artEle.varnr,filter)!=null) artGlue.getsortFullText(artEle.art_no, artEle.varnr,filter) else "",artEle.varnr, artEle.gebi_nr, artEle.subsysNumber,artEle.sizeText,artEle.contentBuyingBundle,0, false, 0, 0, false, ele)
                
               exEntity.stWish_=(artEle.stWish) 
               resultLb.append(exEntity)
            }) // end of li.foreach
          }
          /* If article is not prepared by "NIGHT RUN"  [ not in the DB ], then  appedn the "IN MEMORY "artcile as it is to the result LB */
          case false => {
            resultLb.append(artEle)
          }

        } // end of match 

      })
    } catch {
      case e: Exception => {
        log.error("getStkOrdEntities operation of Articles is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (rs != null) rs.close()
    } //end of try  
    resultLb
  } // end of  buildExistsArtDCStRelation   
  
  
  
  
  /*
   * set the valid DC to the articles 
   */
  
  def isSelectedDC(selDC: String, artDC: Int): Boolean = {
      if (selDC.size > 0) artDC == selDC.toInt else true
    }
  def getDCInfo (lbExArt:ListBuffer[StockAssignExchangeArtEntity],filter: StockAssignSelectedEntity ): ListBuffer[StockAssignExchangeArtEntity]={
		  var resultLb = new  ListBuffer[StockAssignExchangeArtEntity]
		  
  			/* Get the art, dc, st info from in memory data */
      /* Article DC St master  data Refresh is skipping after De performance issue in STAS*/
			var artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filter.orderDay,null, false)
			var mdResult = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") 
					&& ele.projId == filter.projektID && ele.bkCode <= 2 &&
					(filter.orderDay.compareTo(ele.fromDt) >= 0 && filter.orderDay.compareTo(ele.toDt)<=0 )
					&& isSelectedDC(filter.selDC, ele.dcId)))
			/** Loop through each new art param */
			lbExArt.foreach(newParam => {				
				var artID = ArtVarGeb(newParam.art_no, newParam.varnr, newParam.gebi_nr)				
				var li = mdResult.filter(artDcStTreeTnty => {artDcStTreeTnty.avg.equals(artID)})
				var lbStoreEntities = new ListBuffer[EXStoreEntity]
				li.foreach(ele => {
					
				    val dc = EXDCEntity(newParam.art_no,newParam.varnr,newParam.gebi_nr,ele.dcId)
					var exEntity =  StockAssignExchangeArtEntity(
					    				   newParam.sortGrpNr
			    						  ,newParam.art_no
			    						  ,newParam.art_bez
			    						  ,newParam.sorten_text
                        ,if(artGlue.getsortFullText(newParam.art_no, newParam.varnr,filter)!=null) artGlue.getsortFullText(newParam.art_no, newParam.varnr,filter) else ""
			    		 				  ,newParam.varnr
			    		 				  ,newParam.gebi_nr
			    		 				  ,newParam.subsysNumber
			    		 				  ,newParam.sizeText
			    		 				  ,newParam.contentBuyingBundle
			    		 				  ,0
			    		 				  ,false
			    		 				  ,0
			    		 				  ,0
			    		 				  ,false
			    		 				  ,dc
			    		 				  ,ele.hierLfd
	    		 				  	)
				    exEntity.stWish_=(newParam.stWish) 
				    resultLb.append(exEntity)
				})  // end of li.foreach
			}) // end of  lbExArt.foreach
					
	resultLb		
  } // end of getDCInfo
  

  /*
   * set the stores to the  DC for the exchangeble articles 
   */
  def setStoreListToDC (lbExArt:ListBuffer[StockAssignExchangeArtEntity],filter: StockAssignSelectedEntity ): ListBuffer[StockAssignExchangeArtEntity]={
		var resultLb = new  ListBuffer[StockAssignExchangeArtEntity]
		
		/* prepare the list of article and DC list by grouping AVG and DCNR*/
		val li = lbExArt.groupBy(a=>a.art_no+a.varnr+a.gebi_nr +a.dcEntity.dcNr).values
		
		li.foreach(groupEle=>{
			  var lbStore = new ListBuffer[EXStoreEntity]
			  /* preparing the store list*/
			  groupEle.foreach(artEle => {
				  	lbStore.append(EXStoreEntity(artEle.hierLFD))
			  })
			  	/*preparing the DC with store list*/
			    val dcEnt = EXDCEntity(groupEle(0).art_no,groupEle(0).varnr,groupEle(0).gebi_nr,groupEle(0).dcEntity.dcNr,lbStore)
			    
			    /*preparing article with article ,DC and store info*/
				var exEntity =  StockAssignExchangeArtEntity(
		    						   groupEle(0).sortGrpNr
									  ,groupEle(0).art_no
		    						  ,groupEle(0).art_bez
		    						  ,groupEle(0).sorten_text
                      ,if(artGlue.getsortFullText(groupEle(0).art_no, groupEle(0).varnr,filter)!=null) artGlue.getsortFullText(groupEle(0).art_no, groupEle(0).varnr,filter) else ""
		    		 				  ,groupEle(0).varnr
		    		 				  ,groupEle(0).gebi_nr		    		 				  
		    		 				  ,groupEle(0).subsysNumber
		    		 				  ,groupEle(0).sizeText
		    		 				  ,groupEle(0).contentBuyingBundle
		    		 				  ,0
		    		 				  ,false
		    		 				  ,0
		    		 				  ,0
		    		 				  ,false
		    		 				  ,dcEnt
    		 				  	)
			    
			    resultLb.append(exEntity)
		  
		  
		})
  
		resultLb	  
  } // end of setStoreListToDC
  
  
  
  /*
	 * Update MOQ and FACTOR for the DC and article
	 */
    def setMOQAndFactor(lbExArt:ListBuffer[StockAssignExchangeArtEntity],con: Connection)= {
		 val pStmt = con.prepareStatement(hierLfdAndSaleLineNrQry.toString())
		 try{
		   
		     log.debug(" hierLfdAndSaleLineNrQry.toString():"+hierLfdAndSaleLineNrQry.toString() )
			 /*
			  * Get the hier lfd and salesLineNr  from rt_vl2 and  zb_vl which is active
			  */
			 val lisalesHierLfd = getHierLfdAndSaleLineNr(con,pStmt)
 				var lfd = 0; var salesLineNr = 0;
				if(lisalesHierLfd.size >= 2) { lfd = lisalesHierLfd(0); salesLineNr  = lisalesHierLfd(1) }
			 lbExArt.foreach(eleArt => {
		       /*
		       * Getting  moq and factor for  the DC and article 
 	    	   */
			  //  log.debug(" setMOQAndFactor: lfd:"+lfd)
			   // log.debug(" setMOQAndFactor: salesLineNr:"+salesLineNr)
		        val liMoqOrdFact = getMOQAndFactor(eleArt.art_no,eleArt.varnr,eleArt.gebi_nr,eleArt.dcEntity.dcNr,lfd,con)       
				var moq = 1f; var orderFactor = false;
				if(liMoqOrdFact.size >= 2) { moq = liMoqOrdFact(0); orderFactor  = (if(liMoqOrdFact(1) == 0f) false else true) }
				
		        eleArt.dcmoq_= (moq)
		        eleArt.dcMoqFactor_= (orderFactor)
 			  
 			 })// end of article
		    }catch {
		    	case sqlE:SQLException => { 
				log.error("updMOQAndFactor for a given filter criteria is failed:" ,sqlE)
				throw sqlE
		    	}
		    	case e:Exception => {
		 		log.error("updMOQAndFactor for a given filter criteria is failed:" ,e)
				throw e
		    	}
	     	} finally {
	     		if (pStmt != null) pStmt.close()
	     	}//end of finally
  } // end of updMOQAndFactor   
   
   
 /**
   * To get the moq and  factor   for that DC and article
   */ 	
	def getMOQAndFactor( artNo: Int, varNo: Int, bundleNo: Int,dcNo:Int,storeHielLfd: Int,con: Connection):  ListBuffer[Float] = {		
	  var liResult = new ListBuffer[Float]()
		try {
			var stmt: CallableStatement = con.prepareCall("{call zb020k01.GET_MIAB_MENGE_VIELFACH(?,?,?,?,?,?,?,?)}")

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
			case e: Exception => log.error(" getMOQAndFactor:" ,e)
			throw e
		}

		liResult
	}//end of getMOQAndFactor
  
  
 	  /**
   * To get the HIERLFD and salesLineNr
   */ 
 	def getHierLfdAndSaleLineNr(con: Connection ,pStmt: PreparedStatement) :  ListBuffer[Int] = {
	 	var rs: java.sql.ResultSet = null
	 	var liResult = new ListBuffer[Int]()
	 	try {
 		 	 rs = pStmt.executeQuery()	
 		 	 while (rs.next()) {							
 		 		 liResult.append(rs.getInt("hierLfd"))
 		 		 liResult.append(rs.getInt("salesLineNr"))
 		 	 	}//end of while
		 	} catch {
		 			case e: Exception => log.error("" ,e)
		 			throw e
		 	}finally {
		 		if (rs != null) rs.close()
		 	}
 	liResult		
   }// end of getHierLfdAndSaleLineNr 
  
  
  
   /*
    * set the total rem.Qty at article and DC level 
    */
   def setToalRemQty(lbExArt:ListBuffer[StockAssignExchangeArtEntity],con: Connection,filter: StockAssignSelectedEntity,isFromBBD:Boolean = false): Unit={
     	var prst:PreparedStatement = null
     	var artNrs = new StringBuffer
     	lbExArt.foreach(ele => {
        artNrs.append(ele.art_no)
        artNrs.append(",")
      })
      artNrs = artNrs.deleteCharAt(artNrs.length() - 1)
     	//var lbResult = new scala.collection.mutable.HashMap[ArtVarGeb,StockAssignExchangeArtEntity]
		try {
      val remStkQry = getRemStockQry.toString() + """AND zlb.ART_NR in (""" + artNrs + """) """ + getClause(filter.puar,isFromBBD).toString() + remStkGroupBy
      log.debug("setToalRemQty() : remStkQry: " + remStkQry)
      prst = con.prepareStatement(remStkQry.toString())
      prst.setInt(1, filter.projektID)
      prst.setDate(2, DateUtil.toSqlDate(filter.deliveryDaySID))
      prst.setDate(3, DateUtil.toSqlDate(filter.orderDay))
      prst.setDate(4, DateUtil.toSqlDate(filter.orderDay))      
      val rs = prst.executeQuery()			  
			  while (rs.next()) {	
				val artNr       = rs.getInt("artNr")
				val varNr       = rs.getInt("varNr")
				val gebiNr    	= rs.getInt("gebiNr")
				val dcNr    	= rs.getInt("dcNr")
				val totalRemQty = rs.getFloat("remStk")
				val oldestDelDay = rs.getDate("oldestDelDay")
				val artId = new ArtVarGeb(artNr, varNr, gebiNr) 
				lbExArt.foreach( ele =>{
				  if( artId == ele.avg  && ele.dcEntity.dcNr == dcNr) {
				    log.debug ( " artNr:" +ele.art_no+" varNr:"+ele.varnr+" gebiNr:"+ele.gebi_nr+" totalRemQty: "+totalRemQty)
			           
				    /* ufm 824 removed this check because now we are fetched the stock orders which has distributions only from query */
				     /* if (oldestDelDay.compareTo(DateUtil.toSqlDate(filter.deliveryDaySID)) == 0) {
				     
			              if (hasDistribution(oldestDelDay, con, artId, dcNr, filter.puar)) {
				    ele.availableStock_=(totalRemQty)
				    ele.oldestDelDay_=(oldestDelDay)
			              }
			
			            } else {
			              ele.availableStock_=(totalRemQty)
			              ele.oldestDelDay_=(oldestDelDay)
			            }*/  
				    ele.availableStock_=(totalRemQty)
			      ele.oldestDelDay_=(oldestDelDay)
			    }
			  })
			}// end of while loop
			  if (rs != null) rs.close()
		}catch {
			case sqlE:SQLException => { 
				log.error("setToalRemQty()  failed:" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
				log.error("setToalRemQty()  failed:" ,e)
				throw e
			}
		} finally {
		   if (prst  != null) prst.close()
		}//end of try
   } // end of 	setToalRemQty
   
   
   
   /*
    * set the total rem.Qty at article and DC level 
    */
   def setUFMStockQty(lbExArt:ListBuffer[StockAssignExchangeArtEntity],con: Connection,filter: StockAssignSelectedEntity,isFromBBD:Boolean = false): Unit={
     	var prst:PreparedStatement = null
     	var artNrs = new StringBuffer
     	lbExArt.foreach(ele => {
        artNrs.append(ele.art_no)
        artNrs.append(",")
      })
      artNrs = artNrs.deleteCharAt(artNrs.length() - 1)
     	//var lbResult = new scala.collection.mutable.HashMap[ArtVarGeb,StockAssignExchangeArtEntity]
		try {
      val remStkQry = getUFMStockQry.toString() + """AND zlb.ART_NR in (""" + artNrs + """) """ + getClause(filter.puar,isFromBBD).toString() + remStkGroupBy +")"
      log.debug("setToalRemQty() : remStkQry: " + remStkQry)
      prst = con.prepareStatement(remStkQry.toString())
      prst.setInt(1, filter.projektID)
      prst.setDate(2, DateUtil.toSqlDate(filter.deliveryDaySID))
      prst.setDate(3, DateUtil.toSqlDate(filter.orderDay))
      prst.setDate(4, DateUtil.toSqlDate(filter.orderDay))      
      val rs = prst.executeQuery()			  
			  while (rs.next()) {	
				val artNr       = rs.getInt("artNr")
				val varNr       = rs.getInt("varNr")
				val gebiNr    	= rs.getInt("gebiNr")
				val dcNr    	= rs.getInt("dcNr")
				
				val ufmStock = rs.getFloat("ufmstk")
				val artId = new ArtVarGeb(artNr, varNr, gebiNr) 
				lbExArt.foreach( ele =>{
				  if( artId == ele.avg  && ele.dcEntity.dcNr == dcNr) {
				    log.info ( " artNr:" +ele.art_no+" varNr:"+ele.varnr+" gebiNr:"+ele.gebi_nr+" ufmStock: "+ufmStock)
			      ele.ufmStock = ufmStock
				  }
			  })
			}// end of while loop
			  if (rs != null) rs.close()
		}catch {
			case sqlE:SQLException => { 
				log.error("setUFMStockQty()  failed:" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
				log.error("setUFMStockQty()  failed:" ,e)
				throw e
			}
		} finally {
		   if (prst  != null) prst.close()
		}//end of try
   } // end of 	setUFMStockQty

   /**
    * This method will check distributions from the stock if the oldest delivery date is equal to
    * store delivery date.
    */
  def hasDistribution(oldestDelDate: Date, con: Connection, avg: ArtVarGeb, dcNr: Int, puar: Int): Boolean = {
    var pstmt: PreparedStatement = null
    var hasDist = false
    try {
      val finalCheckDistributions = checkDistributions + getClause(puar)
      pstmt = con.prepareStatement(finalCheckDistributions.toString())
      pstmt.setInt(1, dcNr)
      pstmt.setDate(2, oldestDelDate)
      pstmt.setInt(3, avg.artNo)
      pstmt.setInt(4, avg.varNo)
      pstmt.setInt(5, avg.gebNo)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        hasDist = true
      }
    } catch {
      case sqlE: SQLException => {
        log.error("hasDistribution()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("hasDistribution()  failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    hasDist
  }

 
	  /* 
	   *  Prepare stock order article entities
	   */
  def getExArtEntities (params: StockAssignSelectedEntity, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): ListBuffer[StockAssignExchangeArtEntity] = {
      var hmSOArtResult = new ListBuffer[StockAssignExchangeArtEntity]
	  artMD.foreach(ele => {	
	    val dc = EXDCEntity(ele._2.artno,ele._2.varno,ele._2.gbno,-1)
	    var artEntity =  StockAssignExchangeArtEntity(
	    							ele._2.sgNr
	    						  , ele._2.artno
	    						  ,ele._2.articleDescription
	    						  ,ele._2.sortText
                    ,if(artGlue.getsortFullText( ele._2.artno,  ele._2.varno,params)!=null) artGlue.getsortFullText(ele._2.artno,  ele._2.varno,params) else ""
	    		 				  ,ele._2.varno
	    		 				  ,ele._2.gbno
	    		 				  ,ele._2.subSysNr
	    		 				  ,ele._2.sizeText
	    		 				  ,ele._2.cntBundle
	    		 				  ,0
	    		 				  ,false
	    		 				  ,0
	    		 				  ,0
	    		 				  ,false
	    		 				  ,dc
	    		 				  ,0
	    		 				  )
		 			hmSOArtResult.append(artEntity)
		 			
	   }) // end of  foreach

	   hmSOArtResult
	} //end of getFilterArticleInfo 

  /* 
	   *  Prepare stock order article entities
	   */
  def getBBDExArtEntities(params: StockAssignSelectedEntity, artMD: HashMap[ArtVarGeb, ArticleInfoEntity], bbdArtList: List[BBDArtEntity]): ListBuffer[StockAssignExchangeArtEntity] = {
    var hmSOArtResult = new ListBuffer[StockAssignExchangeArtEntity]
    bbdArtList.foreach(ele => {
      val avg = ArtVarGeb(ele.artNr, ele.varNr, ele.gebiNr)
      if (artMD.contains(avg)) {
        val masterEntity = artMD.get(avg).get
        val dc = EXDCEntity(masterEntity.artno, masterEntity.varno, masterEntity.gbno,-1 )
        var artEntity = StockAssignExchangeArtEntity(
          masterEntity.sgNr, masterEntity.artno, masterEntity.articleDescription, masterEntity.sortText,if(artGlue.getsortFullText(masterEntity.artno, masterEntity.varno,params)!=null) artGlue.getsortFullText(masterEntity.artno, masterEntity.varno,params) else "", masterEntity.varno, masterEntity.gbno, masterEntity.subSysNr, masterEntity.sizeText, masterEntity.cntBundle, 0, false, 0, 0, false, dc, 0)
          artEntity.bbdQty = ele.bbdQty
          artEntity.bbdDate = ele.bbdDate
         
          hmSOArtResult.append(artEntity)
      }
		 			
	   }) // end of  foreach

	   hmSOArtResult
	}//end of getFilterArticleInfo 
 
 
 
 
   /* 
     * Preparation of filtered artikels 
     */
    def getFilterArticleInfo (params: StockAssignSelectedEntity, artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity],artNr:String, artDesc:String,varNr:String,sgNr:String,merchGrp:String): HashMap[ArtVarGeb,ArticleInfoEntity] = {
		 var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
    
		 
		 log.debug(" puar "+params.puar+" project "+params.projektID+" artnr"+artNr+" artDesc"+artDesc +" varNr"+varNr)
		 
	    /*
	     * Filtered artikels based on the puar.Assuming PUAR always mandatory
	     */    
	    hmResult = getPuarArtikels(params.puar.toString,artMD)
   

	    /*
	     * Filtered artikels based on the  projektID
	     */
	    if(params.projektID != 0 && !params.projektID.equals("")){
	      hmResult = getArtBsdOnPrjIdSearch(params.projektID,hmResult) // pass hmResult as parameter
	    }	    
	    
	    
    
	    /*
		* Filtered artikels based on the  article NUmber
	    */
	    if(artNr != null && !artNr.equals("")){
	      hmResult = getArtBsdOnArtNoSearch(   UFMUtils.doSplit(artNr.toString) ,hmResult) // pass hmResult as parameter
	    }
    
	    /*
	     *Filtered article based on the  artDesc 
	     * 
	     */
	    if(artDesc != null && !artDesc.equals("")){
	      hmResult = getArtBsdOnArtDescSearch(artDesc,hmResult) // pass hmResult as parameter
	    }
    
	    
	    /*
	     * Filtered artikels based on the  varNo 
	     */
	    if(varNr != null && !varNr.equals("")){
	      hmResult = getArtBsdOnvarNoSearch(UFMUtils.doSplit(varNr.toString),hmResult) // pass hmResult as parameter
	    }	    
	    
	    /*
	     * Filtered artikels based on the  sgNo 
	     */
	    if(sgNr != null && !sgNr.equals("")){
	      hmResult = getArtBsdOnsgNoSearch(UFMUtils.doSplit(sgNr.toString),hmResult) // pass hmResult as parameter
	    }

      hmResult
  	}//end of getFilterArticleInfo
 
 
 
 	    
   /* 
	* Get the valid articles based on puar, search from MD
	*/
	def getPuarArtikels(puar: String,artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]	
	      artMD.foreach(ele => if(ele._2.eksg == puar.toInt) {
	      hmResult += (ele._1 -> ele._2) // add to the map
	   })
	   //log.debug("filterrd list size:  "+hmResult.size)
	  hmResult
	}//end of getPuarArtikels
 
 
 /* 
	* Get the valid articles based on project id, search from MD
	*/
	def getArtBsdOnPrjIdSearch(projectID: Int, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]	
	      artMD.foreach(ele => if(ele._2.projId == projectID) {
	      hmResult += (ele._1 -> ele._2) // add to the map
	   })
	   //log.debug("filterrd list size:  "+hmResult.size)
	  hmResult
	}//end of getArtBsdOnPrjidSearch
		
	
 	
	/* 
	 * Get the valid articles based on article numbers, search from MD
	 */
	def getArtBsdOnArtNoSearch(artli: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
	  if(artli !=null && artli.trim() != ""){
	    val arrArtikel: Array[String] = if (artli.contains(','))artli.split(',')
	  				   else  Array("")	
	  	if(artli.contains(',')){
		     for ( x <- arrArtikel ) {
		         if(checkIfNumber(x)) {
		    	 	  artMD.foreach(ele => if(ele._2.artno == x.toInt) {
				      hmResult += (ele._1 -> ele._2) // add to the map
		    	  })
		        } 
		      }
	  	}else if (artli.contains('%')) {
	  	  // Article String contains a % at the beginning and/or end
	  	  val convertedArtli = artli.replaceAll("[>;<;%;=]", "") // now contains only the artNo
	  	  var searchCase = 0
	      if (artli.startsWith("%")) searchCase = 1
	      if (artli.endsWith("%")) searchCase += 2
	      // now check which operation is necessary
	      if (searchCase == 1) artMD.foreach(ele => if(ele._2.artno.toString.endsWith(convertedArtli)) hmResult += (ele._1 -> ele._2) )
	      if (searchCase == 2) artMD.foreach(ele => if(ele._2.artno.toString.startsWith(convertedArtli)) hmResult += (ele._1 -> ele._2) )
	      if (searchCase == 3) artMD.foreach(ele => if(ele._2.artno.toString.contains(convertedArtli)) hmResult += (ele._1 -> ele._2) )	      
	  	}
		else {
	  	   if(checkIfNumber(artli)) {
	  		artMD.foreach(ele => if(ele._2.artno == artli.toInt) {
		    hmResult += (ele._1 -> ele._2) // add to the map
		   })
	  	  } 
	  	}
	  }
	  //log.debug("filterrd list size:  "+hmResult.size)
	  hmResult
	}//end of getArtBsdOnArtNocSearch	
 

	
/* 
	 * Get the valid articles based on artikel description, search from MD
	 */
	def getArtBsdOnArtDescSearch(artDesc: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
	  /* Apply article description filter, on master list */
        if (artDesc !=null && artDesc.trim() != "") {
          /* Wild card search */
          if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            artMD.foreach(ele => if(ele._2.articleDescription.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
   	  			hmResult += (ele._1 -> ele._2) // add to the map
		     })
          } else if (artDesc.trim().startsWith("%")) {          	
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            artMD.foreach(ele => if(ele._2.articleDescription.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
   	  			hmResult += (ele._1 -> ele._2) // add to the map
		     })            
            
          } else if (artDesc.trim().endsWith("%")) {          	
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            
            artMD.foreach(ele => if(ele._2.articleDescription.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
   	  			hmResult += (ele._1 -> ele._2) // add to the map
		     })               
		     
          } else {
            var descCriteria = artDesc
            artMD.foreach(ele => if(ele._2.articleDescription.trim.equalsIgnoreCase(descCriteria.trim().toLowerCase)) {
   	  			hmResult += (ele._1 -> ele._2) // add to the map
            })
          }  // end of else 
        }// end of "artDesc" null check
	  

	  hmResult
	}//end of getArtBsdOnArtDescSearch	  	
  /*
	 * Get the valid articles based on varNo, search from MD
	 */
	def getArtBsdOnvarNoSearch(varNr: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
	  if(varNr !=null && varNr.trim() != ""){
	    val arrSg: Array[String] = if (varNr.contains(','))varNr.split(',')
	  				   else  Array("")	
	  	if(varNr.contains(',')){
		     for ( x <- arrSg ) {
		       if(checkIfNumber(x)) {
	    	 	  artMD.foreach(ele => if(ele._2.varno == x.toInt) {
			      hmResult += (ele._1 -> ele._2) // add to the map
			     })		
		       } 
		     }
	  	}else {
	  	  if(checkIfNumber(varNr)) {
	  		artMD.foreach(ele => if(ele._2.varno == varNr.toInt) {
		    hmResult += (ele._1 -> ele._2) // add to the map
		   })
	  	  } 
	  	}
	  }
	  //log.debug("filtered list size:  "+hmResult.size)
	  hmResult
	}//end of getArtBsdOnsgNoSearch		
		
	
	
	/* 
	 * Get the valid articles based on sgNr, search from MD
	 */
	def getArtBsdOnsgNoSearch(sgNr: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
	  if(sgNr !=null && sgNr.trim() != ""){
	    val arrSg: Array[String] = if (sgNr.contains(','))sgNr.split(',')
	  				   else  Array("")	
	  	if(sgNr.contains(',')){
		     for ( x <- arrSg ) {
		       if(checkIfNumber(x)) {
	    	 	  artMD.foreach(ele => if(ele._2.sgNr == x.toInt) {
			      hmResult += (ele._1 -> ele._2) // add to the map
			     })		
		       } 
		     }
	  	}else {
	  	  if(checkIfNumber(sgNr)) {
	  		artMD.foreach(ele => if(ele._2.sgNr == sgNr.toInt) {
		    hmResult += (ele._1 -> ele._2) // add to the map
		   })
	  	  } 
	  	}
	  }
	  //log.debug("filtered list size:  "+hmResult.size)
	  hmResult
	} //end of getArtBsdOnsgNoSearch		

  /*
	 * checking the number validity
	 */
  def checkIfNumber(str: String): Boolean = {
    var isNum = true
    try {
      Integer.parseInt(str)
    } catch {
      case ex: NumberFormatException => isNum = false
      case _: NumberFormatException  => isNum = false
    }
    isNum
  }// end of checkIfNumber 
  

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
 	
   /* To set parameters to prepared statement of the where clause based on the selected filter values */
 /* def getParamsList( filterEnty: StockAssignSelectedEntity)  = {
    val params = ListBuffer[Any]()
    params.+=(filterEnty.distType)
    params.+=(DateUtil.toSqlDate(filterEnty.orderDay))
    params.+=(filterEnty.projektID)
    if (filterEnty.selDC != null && filterEnty.selDC.nonEmpty) {
      params.+=( filterEnty.selDC.toInt)
    }
    if (filterEnty.deliveryDaySID != null && !filterEnty.deliveryDaySID.trim().equals("")) {
      params.+=(DateUtil.toSqlDate(filterEnty.deliveryDaySID))
    }
    if (filterEnty.cutOffTime != null && !filterEnty.cutOffTime.trim().equals("")) {
      if (filterEnty.cutOffTime.trim().equals("1+2")) {
        params.+=(1)
        params.+=(2)
      } else {
        params.+=(filterEnty.cutOffTime.toInt)
      }
    }
    params
  }*/
  //end of getParamsList   
  

 	
 	
 	def debugInfo(artEnt: ListBuffer[StockAssignExchangeArtEntity]) = {
	 	artEnt.foreach(ele => {
	 	  log.debug("==================Start Debug Information=======================================")
	 	    
	 	  log.debug(" artNr:"+ ele.art_no)
	 	  log.debug(" varNr:"+ ele.varnr)
	 	  log.debug(" gebiNr:"+ ele.gebi_nr)
	 	  log.debug(" dcNr:"+ ele.dcEntity.dcNr)
	 	  ele.dcEntity.stEntities.foreach(stEle =>{
	 	    log.debug( " store hierlfd: "+stEle.hierLFD)
	 	  } )
	 	  
	 	  log.debug(" hierLfd:"+ ele.hierLFD)
	 	  
	 	  
	 	  log.debug("=====================End Debug Information=======================================")
	 	})
	}//end of debugInfo 	
 	
 	/* where condition*/
 def getClause(puar: Int, isFromBBD:Boolean=false): StringBuffer = {
    var queryString = new StringBuffer()
    (RootApp.considerOnlyGRE(puar)) match {
      case true  => queryString.append("AND zlb.artikel_status ='GRE'")
      case false => queryString.append("AND (UPPER(zlb.artikel_status) in ( 'EXP','GRE','WWS','QU_UPD','PR_UPD') OR  zlb.artikel_status is null)")	//ufm-784
      
    }
    queryString
  }// end of getClause
 
 
 def getAllStockOrdersListForArt(orderDate: java.sql.Date, prjID: Int, storeDelDate: java.sql.Date, params: StockAssignSelectedEntity, con: Connection,isAutoExchange:Boolean=false,artNr:String=null): ListBuffer[StockOrderEntity] = {
         log.info(s"${RootAppConstants.TRANS_BEGIN} getAllStockOrdersList STAS process started."); 
         var OrderEntLi = new ListBuffer[StockOrderEntity]()
         val finalavlStockOrdersQuery = avlStockOrdersQuery + getClause1(params.puar,isAutoExchange,artNr)
        try {
            val stmt = con.prepareStatement(finalavlStockOrdersQuery.toString())

      //            /* Get the absolute value of a BBXD Lead time */
      //            var leadTime = Integer.parseInt(bbxdLeadTime)
      //            
      //            /* If (delDate - bbxd lead time correction) is Sunday and CONSIDER_SUNDAY_LEADTIME_CORR is false then the lead time has to be reduced
      //             * to get the below date */
      //            if(isSunday(getRequiredDayDate(delDate, leadTime)) && !isSunConForLeadTimeCorr) leadTime = (leadTime + -1)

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
         // log.info(s"${RootAppConstants.TRANS_END} getAllStockOrdersListForArt STAS process ended."+ getLogDuration(startTime))
          log.debug(" Pams for getStockOrdersList:" + " prjID:" + prjID + " storeDelDate:" + storeDelDate)
          log.debug(" No of stock orders fetched from DB: " + OrderEntLi.size)
        }
        OrderEntLi
    } //end of getStockOrdersList 
  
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
 
 /*val avlStockOrdersQuery = """ 
    SELECT DISTINCT

    zlb.art_nr            artnr,

    zlb.var               varnr,

    zlb.gebi_nr           gebinr,

    zb.lager_lief_nr      dcnr,

    zkd.hier_lfd          vlhlfd,

    zlb.vorbest_art_xd_id vorbestartid,

    zlb.tid               tid,

    zlb.bestell_nr        orderno,

    zb.bestell_dat        orderdate,

    zb.liefer_dat         deldate,

    zb.lief_nr            supplno,

    zlb.bestell_menge     ordqty,

    zlb.liefer_menge      recqty,

       --zbv.wa_menge         ufmstock,

    (

        SELECT

            SUM(wa_menge)

        FROM

            zb_bkz_verteilung

        WHERE

                tid_lief = zb.tid

            AND art_nr = zlb.art_nr

            AND var = zlb.var

            AND gebi_nr = zlb.gebi_nr

    )                     AS "wa_menge",

    zlb.verteilte_menge   distqty,

    zkd.nnek_eur          nnek_eur,

    zlb.vorbest_art_xd_id ordartid

FROM

    zb_bestellung           zb,

    zb_lief_bestellung      zlb,

    zb_projektartikel_xd    zpax,

    zb_projekt_art_vl_xd    zpavx,

    zb_ma_nww_hier_kalk_dat zkd

       --zb_bkz_verteilung        zbv

WHERE

        zlb.projektartikel_xd_id = zpax.projektartikel_xd_id

    AND zpax.projektartikel_xd_id = zpavx.projektartikel_xd_id

    AND zb.projekt_vl_xd_id = zpavx.projekt_vl_xd_id

    AND trunc(?) BETWEEN zpax.gueltig_ab AND zpax.gueltig_bis

    AND trunc(?) BETWEEN zpavx.gueltig_ab AND zpavx.gueltig_bis

    AND zpax.projekt_xd_id = ?

    AND zpax.art_nr = zlb.art_nr

    AND zpax.var = zlb.var

    AND zpax.gebi_nr = zlb.gebi_nr

    AND zkd.art_nr = zlb.art_nr

    AND zkd.var = zlb.var

    AND zkd.hier_lfd = ?  -- VL Hier Lfd

    AND zkd.ek_gebi_nr = zlb.gebi_nr

    AND zkd.lief_nr = zb.lager_lief_nr

    AND zb.liefer_dat BETWEEN zkd.gueltig_ab AND zkd.gueltig_bis

    --Store Del Date

    AND zb.liefer_dat <= trunc(?)

    AND zb.tid = zlb.tid

    AND zb.bestell_typ = ?

    AND zb.bestell_status = ?

    AND EXISTS (SELECT 1 FROM

            zb_bkz_verteilung sa

        WHERE

                sa.projektartikel_xd_id = zlb.projektartikel_xd_id

            AND sa.tid_lief = zb.tid

            AND sa.BESTELLUNG_ZUGEORDNET = 1

    )

--and zb.tid=zbv.tid_lief(+)

-- and (zlb.artikel_status is null or NVL (zlb.artikel_status, 'NEW') IN ( 'EXP','GRE') )

  --and zlb.bestell_menge > 0
   """*/
  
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

def getClause1(puar: Int,isAutoExchange:Boolean=false,artNr:String=null): StringBuffer = {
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
  * Get the available stock at article and DC level
  */
  def getRemStockQry():String = {
    
    val result = """
						 SELECT
distinct zlb.art_nr as artNr
,zlb.var as varNr
,zlb.gebi_nr as gebiNr
,zb.lager_lief_nr as dcNr
, nvl(sum ( decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) ),0)
as remStk
, min(zb.liefer_dat) as oldestDelDay
FROM
zb_bestellung zb
,zb_lief_bestellung zlb
,zb_projektartikel_xd zpax
,zb_projekt_art_vl_xd zpavx
WHERE 1 = 1
AND zb.tid = zlb.tid
AND UPPER(zb.BESTELL_TYP) = 'STOC'
AND UPPER(zb.BESTELL_STATUS) = 'EXP'
AND zpax.projekt_xd_id = ?
AND zb.liefer_dat <= trunc(?)
AND nvl( decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) ,0) >0
and exists (SELECT 1
FROM zb_bestellung s, zb_bkz_verteilung sa
WHERE s.tid = sa.tid
AND s.bestell_dat = trunc(sysdate)
and s.bestell_typ in ('BBST','STAS')
and sa.tid_lief=zlb.tid
and sa.art_nr=zlb.art_nr
and sa.var=zlb.var
and sa.gebi_nr=zlb.gebi_nr)
AND zpax.art_nr = zlb.art_nr
AND zpax.var = zlb.var
AND zpax.gebi_nr = zlb.gebi_nr
AND zlb.projektartikel_xd_id = zpax.projektartikel_xd_id
AND zpax.projektartikel_xd_id= zpavx.projektartikel_xd_id
AND zb.projekt_vl_xd_id = zpavx.projekt_vl_xd_id
AND trunc(?) between trunc(zpax.gueltig_ab) and trunc(zpax.gueltig_bis)
AND trunc(?) between trunc(zpavx.gueltig_ab) and trunc(zpavx.gueltig_bis)
      
    			"""
    	result
  }
  
  
  
  /**
  * Get the available stock at article and DC level
  */
  def getUFMStockQry():String = {
    
    val result = """
						 SELECT artnr, varnr, gebinr, dcnr,
DECODE (phystk, 0, 0, (phystk - NVL (gi, 0))) ufmstk
FROM (SELECT DISTINCT zlb.art_nr AS artnr, zlb.var AS varnr,
zlb.gebi_nr AS gebinr, zb.lager_lief_nr AS dcnr,
SUM ((SELECT SUM (wa_menge)
FROM zb_bkz_verteilung
WHERE tid_lief = zb.tid
AND art_nr = zlb.art_nr
AND var = zlb.var
AND gebi_nr = zlb.gebi_nr)
) AS "GI",
SUM (NVL (zlb.liefer_menge, 0)) AS phystk
FROM zb_bestellung zb,
zb_lief_bestellung zlb,
zb_projektartikel_xd zpax,
zb_projekt_art_vl_xd zpavx
WHERE 1 = 1
AND zb.tid = zlb.tid
AND UPPER (zb.bestell_typ) = 'STOC'
AND UPPER (zb.bestell_status) = 'EXP'
AND zpax.projekt_xd_id = ?
AND zb.liefer_dat <= TRUNC (?)
--AND nvl( decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) ,0) >0
AND EXISTS (
SELECT 1
FROM zb_bestellung s, zb_bkz_verteilung sa
WHERE s.tid = sa.tid
AND s.bestell_dat = TRUNC (SYSDATE)
AND s.bestell_typ IN ('BBST', 'STAS')
AND sa.tid_lief = zlb.tid
AND sa.art_nr = zlb.art_nr
AND sa.var = zlb.var
AND sa.gebi_nr = zlb.gebi_nr)
AND zpax.art_nr = zlb.art_nr
AND zpax.var = zlb.var
AND zpax.gebi_nr = zlb.gebi_nr
AND zlb.projektartikel_xd_id = zpax.projektartikel_xd_id
AND zpax.projektartikel_xd_id = zpavx.projektartikel_xd_id
AND zb.projekt_vl_xd_id = zpavx.projekt_vl_xd_id
AND TRUNC (?) BETWEEN TRUNC (zpax.gueltig_ab)AND TRUNC (zpax.gueltig_bis)
AND TRUNC (?) BETWEEN TRUNC (zpavx.gueltig_ab)AND TRUNC (zpavx.gueltig_bis)

      
    			"""
    	result
  }
  
  
  
   
 /*
  * Available Stock Group By Query 
  */
  val remStkGroupBy = 
	  					"""
						 group by
						 zlb.art_nr
						,zlb.var 
						,zlb.gebi_nr
                        ,zb.lager_lief_nr
	  					"""   

 /*
  * Query to get the hier lfd
  */
  val hierLfdAndSaleLineNrQry ="""
                        select  rv.hier_lfd as hierLfd
	  						   ,rv.vl       as salesLineNr
                         from zb_vl zv ,rt_vl2 rv
                        where 1               = 1  
	  					  and zv.hier_lfd= rv.hier_lfd
                          and rv.kz_wws != 899
                          and zv.kz_aktiv = 1 and zv.sub_in_hier_lfd is null 
                          and trunc (sysdate) between trunc(rv.gueltig_ab) and trunc(rv .gueltig_bis) 
                          and ROWNUM < 2 
	  			"""
  val checkDistributions = """
						 SELECT
						    distinct zb.tid        as tid
						 FROM 
						       zb_bestellung zb
						       ,zb_lief_bestellung zlb
    						   ,zb_bkz_verteilung    zbdist

						  WHERE  zb.tid = zlb.tid
						  AND   UPPER(zb.BESTELL_TYP) = 'STOC'
						  AND   UPPER(zb.BESTELL_STATUS) = 'EXP'
 						 -- AND (UPPER(zlb.artikel_status) in ( 'GRE','EXP') 	OR  zlb.artikel_status is null)
                         AND   zlb.tid = zbdist.tid_lief
                         AND zb.lager_lief_nr=?
                         AND zb.liefer_dat = trunc(?)
						 AND zlb.art_nr=?
						 AND zlb.var=?
						 AND zlb.gebi_nr=?
      
	  			""" 



val qry4ArtDCStRelation = """
					  select 
                 distinct zbv.art_nr         as artNr,  
                 zbv.var         as varNr, 
                 zbv.gebi_nr       as gebiNr, 
                 zb_pred.lager_lief_nr as dcNr, 
                 zb_pred.hier_lfd    as stHierLfd
             from zb_projektartikel_xd zpax, 
                  zb_bestellung zb_pred,  
                  zb_bkz_verteilung zbv,
                  zb_temp_artvargebi temp,
                  zb_sortgroup_cfa cfa
          where  1      = 1  
             and temp.art_nr  = zbv.art_nr
             and zpax.projektartikel_xd_id=cfa.projektartikel_xd_id
             and temp.var     = zbv.var
             and temp.gebi_nr = zbv.gebi_nr
             and zpax.art_nr  = zbv.art_nr
             and zpax.var     = zbv.var
             and zpax.gebi_nr = zbv.gebi_nr       
             and zb_pred.tid  = zbv.tid
            --   and zbv.art_nr   = ?
           --  and zbv.var      = ?
           --  and zbv.gebi_nr  = ?
  """
val qry4Stwish = """
  
  SELECT DISTINCT dc,ART_NR,VAR,GEBI_NR,SUM(totalStWish) totalStWish
FROM
(SELECT distinct zb_pred.tid,
zb_pred.lager_lief_nr dc,
  zbv.art_nr art_nr,
  zbv.var var,
  zbv.gebi_nr gebi_nr,
  ( NVL( NVL(zbv.soll_menge_1, 0)+ NVL(zbv.soll_menge_2, 0)+ NVL(zbv.soll_menge_3, 0)+ NVL(zbv.soll_menge_4, 0),0) ) AS totalStWish
FROM zb_projektartikel_xd zpax,
  zb_bestellung zb_pred, --PRED
  zb_bkz_verteilung zbv,
  zb_temp_artvargebi temp
  WHERE 1=1
  AND zb_pred.tid= zbv.tid
  AND zb_pred.projekt_xd_id=zpax.projekt_xd_id
  and temp.art_nr  = zbv.art_nr
  and temp.var     = zbv.var
  and temp.gebi_nr = zbv.gebi_nr
  AND zpax.art_nr = zbv.art_nr
  AND zpax.var = zbv.var
  AND zpax.gebi_nr = zbv.gebi_nr
  AND ( NVL( NVL(zbv.soll_menge_1, 0)+ NVL(zbv.soll_menge_2, 0)+ NVL(zbv.soll_menge_3, 0)+ NVL(zbv.soll_menge_4, 0),0) ) > 0 
  
  						"""
 val qry4StwishforNonSGsearch = """
  
  SELECT DISTINCT dc,ART_NR,VAR,GEBI_NR,SUM(totalStWish) totalStWish
FROM
(SELECT distinct zb_pred.tid,
zb_pred.lager_lief_nr dc,
  zbv.art_nr art_nr,
  zbv.var var,
  zbv.gebi_nr gebi_nr,
  ( NVL( NVL(zbv.soll_menge_1, 0)+ NVL(zbv.soll_menge_2, 0)+ NVL(zbv.soll_menge_3, 0)+ NVL(zbv.soll_menge_4, 0),0) ) AS totalStWish
FROM 
  zb_bestellung zb_pred, --PRED
  zb_bkz_verteilung zbv,
  zb_temp_artvargebi temp
  WHERE 1=1
  AND zb_pred.tid= zbv.tid
  and temp.art_nr  = zbv.art_nr
  and temp.var     = zbv.var
  and temp.gebi_nr = zbv.gebi_nr
  
  AND ( NVL( NVL(zbv.soll_menge_1, 0)+ NVL(zbv.soll_menge_2, 0)+ NVL(zbv.soll_menge_3, 0)+ NVL(zbv.soll_menge_4, 0),0) ) > 0 
  
  						"""
  
  
}