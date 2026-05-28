package net.metrosystems.ufm.common.util.articlesearch

import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.SQLException
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.math.BigDecimal.int2bigDecimal
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtFilterEntity
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.base.web.RootAppConstants._


/**
 * A utility class for search functionality
 */

object ArtSearchUtil {
  val OMScreen_SO = "OMScreen_SO"
  val OMScreen_SD = "OMScreen_SD"
  //val OMScreen_XD = "OMScreen_XD"
  val OMScreen_RU = "OMScreen_RU"
  val OMScreen_BBXD = "OMScreen_BBXD"
  val ProArtScreen = "ProArtScreen"
  val SuppAssignScreen = "SuppAssignScreen"
  val PreOrderingScreenEnum ="PreOrderingScreenEnum"
}

class ArtSearchUtil(afe: ArtFilterEntity) {
  var mdArtResult = ListBuffer[ArtResultEntity]()
  var mdArtList = ListBuffer[ArticleInfoEntity]()

  /**
   * To get the list of MD articles.
   */
    /* IM20837913 to make sure adding articles of the project for which stock order was created*/
  def getMDArts(artValidity: Option[Date] = None,filterOnAssrt: Boolean = false,projID:Long = -1   ) = {
    /** Get the In Memory Article Information */
    try {
      mdArtList = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(if (artValidity == None) new Date() else artValidity.get).values.toList)
    } catch {
      case e: Exception => {
        throw new Exception("  In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArtList.size)

    /** Get the filtered Articles from the Master Data art cache */
        applyFilter(mdArtList,filterOnAssrt,projID)
  } //end of getMDFilterArts

  /**
   * To apply the filter criteria for a given list of MD articles.
   */
     /* IM20837913 to make sure adding articles of the project for which stock order was created*/
  def applyFilter(artMD: ListBuffer[ArticleInfoEntity],filterOnAssrt: Boolean = false  , projID:Long = -1 ): ListBuffer[ArtResultEntity] = {
    var artResult = artMD.filter(_.eksg == afe.puar)

	filterOnAssrt match {
      case true => {
        artResult = artResult.filter(_.projId == projID )
      }
      case _ => /**/
      
    }
	
    /** Filtered artikels based on the  sg  NUmber*/
    if (afe.sgNo != null && !afe.sgNo.equals("")) {
      artResult = getArtBsdOnSgNoSearch(afe.sgNo, artResult) // pass artResult as parameter
    }

    /** Filtered artikels based on the  article NUmber*/
    if (afe.artNo != null && !afe.artNo.equals("")) {
      artResult = getArtBsdOnArtNoSearch(UFMUtils.doSplit(afe.artNo), artResult) // pass artResult as parameter
    }

    /**Filtered article based on the  artDesc */
    if (afe.desc != null && !afe.desc.equals("")) {
      artResult = getArtBsdOnArtDescSearch(afe.desc, artResult) // pass artResult as parameter
    }

    /**Filtered article based on the  art var No */
    if (afe.varNo != null && !afe.varNo.equals("")) {
      artResult = getArtBsdOnArtVarSearch(afe.varNo, artResult) // pass artResult as parameter
    }

    if (!artResult.isEmpty) {
      artResult.foreach(ele => {
        var entity = ArtResultEntity(ele.sgNr, ele.artno, ele.articleDescription, ele.sortText, ele.sizeText, ele.varno, ele.gbno, ele.subSysNr, ele.projektartikelId)
        entity.size_text_=(ele.sizeText)
        entity.cbb_=(ele.cntBundle)
        mdArtResult += entity
      })
    }

    mdArtResult
  } //end of getFilterArticleInfo

  /**
   * Get the valid articles based on article numbers, search from MD
   */
  def getArtBsdOnArtNoSearch(artStr: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
    var artResult = ListBuffer[ArticleInfoEntity]()

    if (artStr != null && artStr.trim() != "") {
      var arrArtikel: Array[String] = if (artStr.contains(',')) artStr.split(',')
      else Array("")
      if (artStr.contains(',')) {
        arrArtikel = arrArtikel.distinct    //ufm-1016
        for (x <- arrArtikel) {
          if (checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.artno == x.toInt) {
              artResult += (ele) // add to the List
            })
          }
        }
      } else {
        if (checkIfNumber(artStr)) {
          artMD.foreach(ele => if (ele.artno == artStr.toInt) {
            artResult += (ele) // add to the List
          })
        }
      }
    }
    artResult
  } //end of getArtBsdOnArtNocSearch

  /**
   * Get the valid articles based on artikel description, search from MD
   */
  def getArtBsdOnArtDescSearch(artDesc: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
    var artResult = ListBuffer[ArticleInfoEntity]()

    /** Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /* Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => {
          if (ele.articleDescription.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
            artResult.append(ele) // add to the list
            //println("given string" + resDescCriteria + "comparing string " + ele.articleDescription)
          }

        })
      } else if (artDesc.trim().startsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele.articleDescription.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })

      } else if (artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele.articleDescription.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })

      } else {
        var descCriteria = artDesc
        artMD.foreach(ele => if (ele.articleDescription.trim.equalsIgnoreCase(descCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } // end of else 

    } // end of "artDesc" null check
    artResult
  }

  /**
   * Get the valid articles based on article var no, search from MD
   */
  def getArtBsdOnArtVarSearch(varNo: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
    var artResult = ListBuffer[ArticleInfoEntity]()

    if (checkIfNumber(varNo)) {
      artResult = artMD.filter(_.varno == varNo.toInt)
    }
    artResult
  } //end of getArtBsdOnArtVarSearch

  /**
   * Get the valid articles based on article var no, search from MD
   */
  def getArtBsdOnSgNoSearch(sgNo: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
    var artResult = ListBuffer[ArticleInfoEntity]()

    if (checkIfNumber(sgNo)) {
      artResult = artMD.filter(_.sgNr == sgNo.toInt)
    }
    artResult
  } //end of getArtBsdOnArtVarSearch  

  /**
   * To check whether the given string is number or not.
   */
  def checkIfNumber(str: String): Boolean = {
    var isNumber = true
    try {
      Integer.parseInt(str)
    } catch {
      case ex: NumberFormatException => isNumber = false
      case _: NumberFormatException => isNumber = false
    }
    isNumber
  } // end of checkIfNumber

  //================================================================================================================================

  /**
   * To add the supplier entities to the filtered
   * artikel entities [ArtVarGeb  StkOrdSupplierEntity]
   * 
   * Note: existArtsFilter:  filter criteria for existing order no articles not shown in article result panel
   * Ex: - please refer ordNoFilter_SO, ordNrFilter_RUSH, ordNrFilter_BBXD at the end of this class. 
   */
  def applySupplierFilter(artLi: ListBuffer[ArtResultEntity], ordSuppInfo:(Long, Int), conParm: Option[Connection] = None, existArtsFilter:String = ""): ListBuffer[ArtResultEntity] = {
    var result = ListBuffer[ArtResultEntity]()
    var con: Connection = null
    if (conParm != None) con = conParm.get
    else {
      con = RootApp.datasource.getConnection(); con.setAutoCommit(false)
    }

    var prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    var prstTempIns: PreparedStatement = null
    var prst: PreparedStatement = null

    try {
      /** Inserting filtered articles into temp table and joining with the article supplier master data tables */
      artLi.foreach(art => {
        prstIns.setInt(1, art.art_no)
        prstIns.setInt(2, art.varnr)
        prstIns.setInt(3, art.gebi_nr)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /** Insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.*/
      val tempInsQry = getTempArtVarGebiSuppQuery() + getTempAVGSuppQryWhereClause(ordSuppInfo._2)
      prstTempIns = con.prepareStatement(tempInsQry)
      log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)

      log.debug("Start  tempArtVarGebiSuppQuery...Call=>" + System.currentTimeMillis())
      prstTempIns.execute()
      log.debug("End  tempArtVarGebiSuppQuery...  Call=>" + System.currentTimeMillis())

      /* Prepare the artikel and supplier query by taking the selected input 
      val artSuppQuery = getArtSuppQryHead() + ordNoFilter + getArtSuppQryHeadWhereClause(ordSuppInfo._2)*/
      val artSuppQuery = getArtSuppQryHead() + existArtsFilter + getArtSuppQryHeadWhereClause(ordSuppInfo._2)

      log.debug("Query for Article  Supplier from master tables Info:" + artSuppQuery)
      val prst = con.prepareStatement(artSuppQuery.toString())
      prst.setLong(1, ordSuppInfo._1)
      log.debug("Start  artSuppQuery ...Call=>" + System.currentTimeMillis())
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      var suppLi = new ListBuffer[Int]()
      while (rs.next()) {
        // Supplier Entity
        var artNr = rs.getInt("artNr")
        var varNr = rs.getInt("varNr")
        var gebiNr = rs.getInt("gebiNr")
        var suppNr = rs.getInt("suppNr")
        var suppName = rs.getString("suppName")
        result.appendAll(artLi.filter(_.avg == ArtVarGeb(artNr, varNr, gebiNr)))
      } //end of while

      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getArtSuppList for a given filter criteria is failed:" ,e)
        throw e
      }
    } finally {
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (con != null && conParm == None) { con.commit(); con.close() }
    } //end of try

    result
  } //end of addArtSuppList

  /**
   * To set BUBP price
   */
  def setBUBP(artLi: ListBuffer[ArtResultEntity], ordEnty: OMSOOrderEntity, con: Connection) = {

    val prstBUBPIns = con.prepareStatement(tempCalcBUBPQuery.toString() + getTempAVGSuppQryWhereClause(ordEnty.suppNo))
    log.debug(" prstBUBPIns:" + tempCalcBUBPQuery.toString() + getTempAVGSuppQryWhereClause(ordEnty.suppNo))

    val defBUBPParamStmt = con.prepareStatement(defBUBPParamQuery.toString())
    log.debug(" defBUBPParamStmt:" + defBUBPParamQuery.toString())

    val pBUBPPriStmt = con.prepareStatement(bubpPriceQuery.toString())
    log.debug(" pBUBPPriStmt:" + bubpPriceQuery.toString())

    var defBUBParam = 0
    try {
      /*inserting 	data from ma_var_lief_dat to GTT table  "zb_temp_calc_bubp"*/
      prstBUBPIns.execute()

      /*Getting the default BUBP parameter*/
      val defRs = defBUBPParamStmt.executeQuery()

      while (defRs.next()) {
        defBUBParam = defRs.getInt("bubpDefParam")
      } //end of while

      log.debug("defBUBParam:" + defBUBParam)
      artLi.foreach(eleArt => {
        val defBUBPDate = if (defBUBParam == 1) ordEnty.delDay else ordEnty.ordDay
        /* Get the bubp price for the given article ,var,suppNr and date */
        val bewBubpPrice = getBUBPPrice(eleArt.art_no, eleArt.varnr, ordEnty.suppNo, ordEnty.ordDay, ordEnty.delDay, defBUBPDate, con, pBUBPPriStmt)
        eleArt.bubp_=(bewBubpPrice)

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

  /** set the article information like article desc from "In Memory Data" */
  def setArticleAddtionalInfo(artRes: ListBuffer[ArtResultEntity], artMD: ListBuffer[ArtResultEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val mdAvgLi = artMD.map(_.avg)
    artRes.foreach(ele => {
      if (mdAvgLi.contains(ele.avg)) {
        val res = artMD.filter(_.avg == ele.avg).head
        //sg no,sorting text,art desc
        ele.sg_no_=(res.sg_no)
        ele.sorten_text_=(res.sorten_text)
        ele.art_bez_=(res.art_bez)
        ele.cbb_=(res.cbb)
      } else {
        try {
          prst = con.prepareStatement(artInfoQry.toString())
          prst.setInt(1, ele.art_no)
          prst.setInt(2, ele.varnr)
          prst.setInt(3, ele.gebi_nr)
          rs = prst.executeQuery()
          while (rs.next()) {
            ele.sg_no_=(rs.getInt("sgNr"))
            ele.sorten_text_=(rs.getString("sort_text"))
            ele.art_bez_=(rs.getString("artDesc"))
          } // end of while loop

        } catch {
          case sqlE: SQLException => {
            log.error("setArticleInfo  failed:" ,sqlE)
            throw sqlE
          }
          case e: Exception => {
            log.error("setArticleInfo  failed:" ,e)
            throw e
          }
        } finally {
          if (prst != null) prst.close()
          if (rs != null) rs.close()
        } //end of try
      } // end of else 
    }) // end of dsd order list loop
  } // end  setArticleInfo

  /**
   * To apply the filter criteria for a given list of article result.
   */
  def applyFilter4ArtResEnty(afe: ArtFilterEntity, result: ListBuffer[ArtResultEntity]): ListBuffer[ArtResultEntity] = {
    var artResult = result

    /** Filtered artikels based on the  sg  NUmber*/
    if (afe.sgNo != null && !afe.sgNo.equals("")) {
      artResult = getResArtsBsdOnSgNoSearch(afe.sgNo, artResult) // pass artResult as parameter
    }
    
    /**Filtered article based on the  artDesc */
    if (afe.desc != null && !afe.desc.equals("")) {
      artResult = getResArtsBsdOnArtDescSearch(afe.desc, artResult) // pass artResult as parameter
    }

    artResult
  } //end of getFilterArticleInfo

  /**
   * Get the valid articles based on article var no, search from art results
   */
  def getResArtsBsdOnSgNoSearch(sgNo: String, artMD: ListBuffer[ArtResultEntity]): ListBuffer[ArtResultEntity] = {
    var artResult = ListBuffer[ArtResultEntity]()

    if (checkIfNumber(sgNo)) {
      artResult = artMD.filter(_.sg_no == sgNo.toInt)
    }
    artResult
  } //end of getResArtsBsdOnSgNoSearch 

  /**
   * Get the valid articles based on article numbers, search from article result
   */
  /*def getResArtsBsdOnArtNoSearch(artStr: String, artMD: ListBuffer[ArtResultEntity]): ListBuffer[ArtResultEntity] = {
    var artResult = ListBuffer[ArtResultEntity]()

    if (artStr != null && artStr.trim() != "") {
      val arrArtikel: Array[String] = if (artStr.contains(',')) artStr.split(',')
      else Array("")
      if (artStr.contains(',')) {
        for (x <- arrArtikel) {
          if (checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.art_no == x.toInt) {
              artResult += (ele) // add to the List
            })
          }
        }
      } else {
        if (checkIfNumber(artStr)) {
          artMD.foreach(ele => if (ele.art_no == artStr.toInt) {
            artResult += (ele) // add to the List
          })
        }
      }
    }
    artResult
  } //end of getArtBsdOnArtNocSearch
*/
  /**
   * Get the valid articles based on artikel description, search from article result
   */
  def getResArtsBsdOnArtDescSearch(artDesc: String, artMD: ListBuffer[ArtResultEntity]): ListBuffer[ArtResultEntity] = {
    var artResult = ListBuffer[ArtResultEntity]()

    /** Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /* Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => {
          if (ele.art_bez.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
            artResult.append(ele) // add to the list
            //println("given string" + resDescCriteria + "comparing string " + ele.art_bez)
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
        var descCriteria = artDesc
        artMD.foreach(ele => if (ele.art_bez.trim.equalsIgnoreCase(descCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } // end of else 
    } // end of "artDesc" null check
    artResult
  } //getResArtsBsdOnArtDescSearch

 /*set  the article and dc SperrStatus (  blocking code ) */
  def setArtDCSperrStatus(artLi: ListBuffer[ArtResultEntity], ordEnty: OMSOOrderEntity, con: Connection)  = {
    var pstm:PreparedStatement = null
    try {
      pstm = con.prepareStatement(this.query4ArtDCSperrStatus.toString())
      log.debug(" query4ArtDCSperrStatus:" + query4ArtDCSperrStatus.toString())
      /* setting the   sperr stat for the article and dc  combination */
      artLi.foreach(eleArt => {
    	  			//QC22625
                    val blnBlockingCode = getArtDcSperrStatus(eleArt.art_no, eleArt.varnr, eleArt.gebi_nr, ordEnty.dcNo,ordEnty.delDay, pstm)
                    eleArt.artDCBlockingCode  = blnBlockingCode
      }) // end of HM

      /*Show only articles which are active for the DC */	
      artLi.foreach( ele=>if(ele.artDCBlockingCode == false ) artLi.-=(ele) )
      
    } catch {
      case sqlE: SQLException => {
        log.error(" setArtDCSperrStatus failed:" ,sqlE)
      }
      case e: Exception => {
        log.error(" setArtDCSperrStatus  failed:" ,e)
      }
    } finally {
      if (pstm != null) pstm.close()
    } //end of try

  } //end of setArtDCSperrStatus

  /* To get the SperrStatus (  blocking code )of the article and dc combination  i.e. if dc sperr status is true then disable the component  */
  def getArtDcSperrStatus(artNr: Int, varNr: Int, gebiNr: Int, dcNr: Int, delDay: Date, pStmt: PreparedStatement): Boolean = {
    var rs: java.sql.ResultSet = null
    val grLevelId = 0
      var blnSLRecFound: Boolean = false
    try {
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, dcNr)
      pStmt.setInt(3, RootApp.vl_HierLfd)
      pStmt.setDate(4, DateUtil.toSqlDate(delDay))

          rs = pStmt.executeQuery()
      while (rs.next()) blnSLRecFound = true
      /*This is special check that if the delivery day is today and record is not found  then check for the next day validity to order the article
       * because in MMS article may be  valid from next day  
       *   */
      (DateUtil.isCurrentDate(delDay) && !blnSLRecFound) match  {
        case true => { pStmt.setDate(4, DateUtil.toSqlDate(DateUtil.getNextDayDate(delDay)))
        rs = pStmt.executeQuery()
        while (rs.next()) blnSLRecFound = true
        }
        case _ => /*nothing to do */
      } // end of match 
      
    } catch {
      case e: Exception => log.error(" getArtDcSperrStatus() " ,e)
    } finally {
      if (rs != null) rs.close()
    }
    blnSLRecFound
  } //end of getArtDcSperrStatus	 	  
  
  
  /**
   * Get the valid articles based on article var no, search from article results
   */
 /* def getResArtsBsdOnArtVarSearch(varNo: String, artMD: ListBuffer[ArtResultEntity]): ListBuffer[ArtResultEntity] = {
    var artResult = ListBuffer[ArtResultEntity]()

    if (checkIfNumber(varNo)) {
      artResult = artMD.filter(_.varnr == varNo.toInt)
    }
    artResult
  } //end of getResArtsBsdOnArtVarSearch
*/
  
      
    
val query4ArtDCSperrStatus = """
					select null as val  from dual where 1=1 
								and exists ( 	select 1 
								 from ma_hier_zuord_lief_dat ma
				      ,zb_temp_artvargebi zta
				where   1               = 1  
	  			AND  ma.art_nr       = zta.art_nr 
                AND  exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
  				AND ma.art_nr       			= ?
  				AND to_number(ma.lief_nr)       = ?
  				AND ma.hier_lfd      = ?  
				AND trunc(?) BETWEEN trunc(ma.gueltig_ab) AND  trunc(ma.gueltig_bis)

)  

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
				AND trunc(sysdate) BETWEEN ma.gueltig_ab AND  ma.gueltig_bis
	  		    AND (  ma.hier_lfd =0 OR  ma.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE  zv.kz_aktiv =1  ) ) 
	  			AND ma.sperr_stat   <=2
                AND  not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
                AND  not exists  (SELECT ats.wert_von  from am_t_steuerung ats  
                                  where to_number(wert_von) = ma.lief_nr
                                    and  upper(dg_name) like '%MDL%'
                                 )
 """
    result
  } //end of getTempArtVarGebiSuppQuery

  def getTempAVGSuppQryWhereClause(suppNo: Int) = {
    "  and to_number(ma.LIEF_NR) in (" + suppNo + ") "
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
			zb_temp_artvargebi_supp  sperr, -----ma_hier_var_gebi_lief_dat sperr 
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
			
			AND not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = li.lief_nr)
			-- AND trunc(sysdate) BETWEEN liallg.gueltig_ab AND liallg.gueltig_bis   ---QC15320
			-- AND trunc(sysdate) BETWEEN sperr.gueltig_ab AND  sperr.gueltig_bis    ---QC15320
			AND sperr.sperr_stat   <=2
		"""
    result
  } //end of getArtDCSuppQryHead  

  def getArtSuppQryHeadWhereClause(suppNo: Int) = { " and to_number(lief.LIEF_NR) in (" + suppNo + ") " }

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
  /**
   * Missing article info from zb_artikel_view table
   */
  val artInfoQry = """
                   select 
						art.art_bez as artDesc, 
    					art.sorten_text as sort_text,
    					art.sg_nummer as sgNr
						from zb_artikel_view  art 
						where  1=1
						and rownum  = 1 
						and art_nr  = ?
						and var     = ?
						and gebi_nr = ?
	  				"""
    
  /**
   * Existing order no articles not shown in article result panel for SO.
   */
  val ordNoFilter_SO = """ 
      						and not	exists ( select  1 from  
                                                zb_lief_bestellung zlb 
    											 where 1=1 
				                                   AND zlb.art_nr        = zta.art_nr 
				                                   AND zlb.var           = zta.var 
				                                   AND zlb.gebi_nr       = zta.gebi_nr                                     
				                                   AND  (artikel_status!='"""+STATUS_DEL+"""' or artikel_status is null) 
				                                   AND  zlb.tid = ? )   
	  				"""

    
  /** 
   * Existing order no articles not shown in article result panel for RUSH order
   */ 
  val ordNrFilter_RUSH = """ 
      						and not	exists ( select  1 from  
                                                zb_bkz_verteilung zbv 
    											 where 1=1 
				                                   AND zbv.art_nr        = zta.art_nr 
				                                   AND zbv.var           = zta.var 
				                                   AND zbv.gebi_nr       = zta.gebi_nr                                     
                                           AND  zbv.status_export_mdls = '"""+STATUS_EXP+"""'
                                           AND  ( zbv.status!= '"""+STATUS_DEL+"""' or zbv.status is null  ) 
				                                   AND  zbv.tid_lief = ? )   
	  				"""

  val proArtQry = """
						SELECT DISTINCT av.sg_nummer AS sortno, 
								av.art_nr AS artno,
                av.gebi_nr AS gebino, 
								av.var AS var,
                av.art_bez AS artdesc,
                pf.inh_vk_halb_pal AS palfact,
								av.gebi as content_bundle,
								av.sorten_text AS sorttext,
								av.groessen_text AS sizetext,
                ZB150K01.getSubsysNr(av.art_nr, av.var, av.gebi_nr, ?, vl.hier_lfd) AS subsys 
                FROM zb_artikel_view av, ma_gebi_ww_dat pf,zb_vl vl 
								WHERE 1 = 1
					            AND pf.art_nr(+) = av.art_nr
					            AND pf.gebi_nr(+) = av.gebi_nr
					            AND av.kz_ek = 1
                      and vl.kz_aktiv = 1  and vl.sub_in_hier_lfd is null  
					            AND TRUNC (?) BETWEEN av.maj_gueltig_ab AND av.maj_gueltig_bis
					            AND TRUNC (?) BETWEEN av.mam_gueltig_ab AND av.mam_gueltig_bis
					            AND TRUNC (?) BETWEEN av.max_gueltig_ab AND av.max_gueltig_bis
  								AND TRUNC (?) BETWEEN pf.gueltig_ab(+) AND pf.gueltig_bis(+)
								 AND EXISTS
								(SELECT 
									1
								  FROM zb_ma_nww_aufl_dat a
								  WHERE 1 =1
								        AND TRUNC(?) BETWEEN a.gueltig_ab AND a.gueltig_bis
								        AND a.aktiv_status = 0
								        AND a.sperr_stat <=2
								        AND a.gueltig_kz =1
								        AND av.art_nr =a.art_nr
								        AND av.var =a.var
								        AND av.gebi_nr = a.ek_gebi_nr)
  	  				          AND (av.art_nr, av.var, av.gebi_nr) NOT IN (
									      SELECT pa.art_nr, pa.var, pa.gebi_nr
					                   FROM zb_projektartikel_xd pa,
					                        zb_projekte_xd proj
					                       --, zb_projekt_art_vl_xd pavl,
					                       -- zb_projekte_vl_xd provl
					                    WHERE 1 = 1
					                       --AND provl.projekt_xd_id = proj.projekt_xd_id
					                       --AND pa.projektartikel_xd_id = pavl.projektartikel_xd_id
					                       --AND pavl.projekt_vl_xd_id = provl.projekt_vl_xd_id
										               AND proj.status != 'CLO'
					                         AND pa.projekt_xd_id = proj.projekt_xd_id
					                         AND (   TRUNC (?) BETWEEN pa.gueltig_ab  AND pa.gueltig_bis
					                         OR TRUNC (?) BETWEEN pa.gueltig_ab AND pa.gueltig_bis
					                         OR pa.gueltig_ab between TRUNC (?) and TRUNC (?)
					                         OR pa.gueltig_bis between TRUNC (?) and TRUNC (?)))
            			
 					"""

                                  
def preArtQry(assortment:String) =    """
              SELECT DISTINCT av.sg_nummer AS sortno,
  av.art_nr                  AS artno,
  av.gebi_nr                 AS gebino,
  av.var                     AS var,
  av.art_bez                 AS artdesc,
  pf.inh_vk_halb_pal         AS palfact,
  av.gebi                    AS content_bundle,
  av.sorten_text             AS sorttext,
  av.groessen_text           AS sizetext
FROM zb_artikel_view av,
  ma_gebi_ww_dat pf,
  zb_projektartikel_xd proj_avg
WHERE 1           = 1
AND pf.art_nr(+)  = av.art_nr
AND pf.gebi_nr(+) = av.gebi_nr
AND av.kz_ek      = 1
and proj_avg.art_nr=av.art_nr
and proj_avg.var=av.var
and proj_avg.gebi_nr=av.gebi_nr
AND TRUNC (?) BETWEEN av.maj_gueltig_ab AND av.maj_gueltig_bis
AND TRUNC (?) BETWEEN av.mam_gueltig_ab AND av.mam_gueltig_bis
AND TRUNC (?) BETWEEN av.max_gueltig_ab AND av.max_gueltig_bis
AND TRUNC (?) BETWEEN pf.gueltig_ab(+) AND pf.gueltig_bis(+)
AND TRUNC (?) BETWEEN proj_avg.gueltig_ab AND proj_avg.gueltig_bis
"""+  assortment+"""
AND (av.art_nr, av.var, av.gebi_nr) NOT IN
  (SELECT DISTINCT pa.art_nr,
    pa.var,
    pa.gebi_nr
  FROM zb_projektartikel_xd pa,
    zb_projekte_xd proj,
    zb_pre_order_avg pre_avg,
    zb_pre_order pre
  WHERE 1               = 1
  AND pre_avg.preord_id =pre.preord_id
  AND pre.preord_id     =? -- id ? 
  AND pre_avg.art_nr    =pa.art_nr
  AND pre_avg.var       =pa.var
  AND pre_avg.ek_gebi_nr=pa.gebi_nr
  AND TRUNC(?) BETWEEN pre.store_sales_from AND pre.store_sales_to
  AND pre.store_sales_from=TRUNC (?) --- ?
  AND pre.store_sales_to=TRUNC (?)
  AND proj.status        != 'CLO'
  AND pa.projekt_xd_id    = proj.projekt_xd_id
  AND ( TRUNC (?) BETWEEN pa.gueltig_ab AND pa.gueltig_bis
  OR TRUNC (?) BETWEEN pa.gueltig_ab AND pa.gueltig_bis
  OR pa.gueltig_ab BETWEEN TRUNC (?) AND TRUNC (?)
  OR pa.gueltig_bis BETWEEN TRUNC (?) AND TRUNC (?))
  )
                  
          """   
val saArtQry = """ 
    				 SELECT 	distinct sa.projektartikel_xd_id projArtId
  
					  FROM zb_bestellung s,
					       zb_bkz_verteilung sa,
					       zb_bestellung o,
					       zb_rt_bkz2_view b,
					       zb_projektartikel_xd pa
						 WHERE s.tid = sa.tid
						   AND o.tid(+) = sa.tid_lief
						   AND b.hier_lfd = s.hier_lfd
						   AND TRUNC (sysdate) BETWEEN b.gueltig_ab AND b.gueltig_bis
						   AND sa.projektartikel_xd_id = pa.projektartikel_xd_id 
						   AND pa.projekt_xd_id = ?
						   AND s.bestell_dat = trunc(?)
						   AND s.liefer_dat = trunc(?)
						   AND s.erste_zweite_lief_kz = ?
  					"""
    
    
}//end of class.