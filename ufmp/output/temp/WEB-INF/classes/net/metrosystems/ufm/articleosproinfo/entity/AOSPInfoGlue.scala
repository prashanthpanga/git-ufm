package net.metrosystems.ufm.articleosproinfo.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.sql.SQLException
import java.io.IOException
import java.sql.PreparedStatement
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import java.sql.Connection

@serializable
class AOSPInfoGlue(selEntity: AOSPSelEntity) extends DBGlue[AOSPInfoEntity] {

  def defaultMapping = (rs: ResultSet) => AOSPInfoEntity(
    rs.getInt("artNr"),
    rs.getInt("varNr"),
    rs.getInt("gebiNr"),
    rs.getString("projectName"),
    rs.getDate("proValidFrom"),
    rs.getDate("proValidTo"),
    rs.getDate("proArtValidFrom"),
    rs.getDate("proArtValidTo"),
    rs.getString("OSGroup"),
    rs.getString("OSName"),
    rs.getDate("osValidFrom"),
    rs.getDate("osValidTo"),
    rs.getDate("osArtValidFrom"),
    rs.getDate("osArtValidTo"))

  def load(id: Int) = _load("", List(id)).head
  def save() = {}
  def save(entitiy: AOSPInfoEntity) = {}
  def update(entity: AOSPInfoEntity) = {}

  def loadAll() = _load("", Nil)

  /** This method gets information of articles */
  def getArtInfoEntites(): ListBuffer[AOSPInfoEntity] = {
    log.debug(" getArtInfoEntites() called ...")
    val result = ListBuffer[AOSPInfoEntity]()
    if (selEntity.artNrs != null && selEntity.artNrs.trim() != "") {
      val con = RootApp.datasource.getConnection()
      try {
        val mdArts = RootApp.proxyMD.getArticleInfoMap(DateUtil.today).values.toList
        // Getting articles info only if article has no OS, and available in project
        val artInfoOnlyInProject = getArtInfoOnlyInProject()
        if (!artInfoOnlyInProject.isEmpty) result.++=:(artInfoOnlyInProject)
        // Getting articles info only if article has OS, and not added in project
        val artInfoWithOutProject = getArtInfoDataWithoutProject()
        if (!artInfoWithOutProject.isEmpty) result.++=:(artInfoWithOutProject)
        // Getting articles info only if article has OS, and added in project
        val articleInfo = getArticleInformationData()
        if (!articleInfo.isEmpty) result.++=:(articleInfo)

        if (!result.isEmpty) {
          result.foreach(ele => {
            ele.projectValidity = frometedValidity(ele.proValidFrom, ele.proValidTo)
            ele.proArtValidity = frometedValidity(ele.proArtValidFrom, ele.proArtValidTo)
            ele.OSGroupValidity = frometedValidity(ele.OSValidFrom, ele.OSValidTo)
            ele.OSArtValidity = frometedValidity(ele.OSArtValidFrom, ele.OSArtValidTo)
            /**To set article information*/
            setArticleInfo(ele,mdArts,con)
          })
        }
      } catch {
        case sqlE: Exception => {
          log.error("Load all Articles failed (SQL)")
          throw sqlE
        }
        case e: Exception => {
          log.error("Load all Articles failed ")
          throw e
        }
      }finally{
         if (con != null) con.close()
      }
    }
    result
  }

  def setArticleInfo(infoEnty: AOSPInfoEntity, mdArts: List[ArticleInfoEntity],con:Connection) {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      var refDate = if(infoEnty.OSArtValidFrom != null && DateUtil.isFutureDate(infoEnty.OSArtValidFrom))infoEnty.OSArtValidFrom else DateUtil.getCurrentDate()
        val avg = ArtVarGeb(infoEnty.artNr, infoEnty.varNr, infoEnty.bdleNr)
      mdArts.filter(_.avg == avg).nonEmpty match {
        case true => {
          val mdArt = mdArts.filter(_.avg == avg).head
          infoEnty.sg_no = mdArt.sgNr
          infoEnty.subSysNo = mdArt.subSysNr
          infoEnty.art_desc = mdArt.articleDescription
          infoEnty.sort_text = mdArt.sortText
          infoEnty.size_text = mdArt.sizeText
          infoEnty.cbb = mdArt.cntBundle
        }
        case false => {
          pStmt = con.prepareStatement(articleInfoQuery)
          pStmt.setDate(1, DateUtil.toSqlDate(refDate))
          pStmt.setInt(2, RootApp.vl_HierLfd)
          pStmt.setInt(3, infoEnty.artNr)
          pStmt.setInt(4, infoEnty.varNr)
          pStmt.setInt(5, infoEnty.bdleNr)
          pStmt.setDate(6, DateUtil.toSqlDate(refDate))
          pStmt.setDate(7, DateUtil.toSqlDate(refDate))
          pStmt.setDate(8, DateUtil.toSqlDate(refDate))
          rs = pStmt.executeQuery()
          while (rs.next()) {
            infoEnty.subSysNo = (rs.getString("subsys")).toInt
            infoEnty.art_desc = rs.getString("artDesc")
            infoEnty.sort_text = rs.getString("sorttext")
            infoEnty.size_text = rs.getString("sizetext")
            infoEnty.cbb = (rs.getString("content_bundle")).toInt
          }
        }
      }

    } catch {
      case sql: SQLException => {
        log.error("setArticleInfo failed " , sql)
      }
      case ex: IOException => {
        log.error("setArticleInfo failed ",  ex)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
     
    }
  }


  /** This method gets information of articles which have project*/
  def getArticleInformationData(): List[AOSPInfoEntity] = {
    log.debug(" getArticleInformationData called ...")
    var artDataQry = ""
    var artInfoLst = List[AOSPInfoEntity]()
    try {
      artDataQry = artInformationQry + selEntity.getWhereClause().toString()
      log.debug(" getArticleInformationData called with Qry :" + artDataQry)
      artInfoLst = _load(artDataQry, Nil)
    } catch {
      case sqlE: Exception => {
        log.error("Load getArticleInformationData failed (SQL):")
        throw sqlE
      }
      case e: Exception => {
        log.error("Load getArticleInformationData failed:")
        throw e
      }
    }
    artInfoLst
  } //end of getArticleInformationData

  /** This method gets information of articles which does not added to any project*/
  def getArtInfoDataWithoutProject(): List[AOSPInfoEntity] = {
    log.debug("getArtInfoDataWithoutProject");
    var artDataQry = ""
    var artInfoLst = List[AOSPInfoEntity]()
    try {
      artDataQry = artInfoWithoutProjectQry + selEntity.getWhereClauseWithOutProject().toString()
      log.debug("getArtInfoDataWithoutProject called with Qry :" + artDataQry)
      artInfoLst = _load(artDataQry, Nil)
    } catch {
      case sqlE: Exception => {
        log.error("Load getArtInfoDataWithoutProject failed (SQL):")
        throw sqlE
      }
      case e: Exception => {
        log.error("Load getArtInfoDataWithoutProject failed:")
        throw e
      }
    }
    artInfoLst
  } //end of getArtInfoDataWithoutProject

  /** This method gets information of Articles in assortment but not in  order schema (IM20714230).*/
  def getArtInfoOnlyInProject(): List[AOSPInfoEntity] = {
    log.debug("getArtInfoOnlyInProject");
    var artDataQry = ""
    var artInfoLst = List[AOSPInfoEntity]()
    try {
      artDataQry = artInAssortmentQuery + selEntity.getWhereOnlyIntProject().toString()
      log.debug("getArtInfoOnlyInProject called with Qry :" + artDataQry)
      artInfoLst = _load(artDataQry, Nil)
    } catch {
      case sqlE: Exception => {
        log.error("Load getArtInfoOnlyInProject failed (SQL):")
        throw sqlE
      }
      case e: Exception => {
        log.error("Load getArtInfoOnlyInProject failed:")
        throw e
      }
    }
    artInfoLst
  } //end of getArtInfoOnlyInProject

  /** Merges validfrom and validto dates */
  def frometedValidity(validfrom: Date, validTo: Date): String = {
    var result = ""
    try {
      if (validfrom != null && validTo != null) {
        result = DateUtil.dateFormat.format(validfrom) + " - " + DateUtil.dateFormat.format(validTo)
      }
    } catch {
      case e: Exception => {
        log.error("frometedValidity failed:")
        throw e
      }
    }
    result
  }

  val artInformationQry =

    """  SELECT DISTINCT osart.art_nr as artNr, osart.var as varNr, osart.gebi_nr as gebiNr, pro.projekt_name as projectName, pro.zeitr_von as proValidFrom,  
		  		pro.zeitr_bis as proValidTo, proart.gueltig_ab as proArtValidFrom,proart.gueltig_bis as proArtValidTo , osgrp.best_schema_grp_bez as OSGroup, 
		  		bestschema.best_schema_bez as OSName,bestschema.gueltig_ab as osValidFrom , bestschema.gueltig_bis as osValidTo,osart.gueltig_ab as osArtValidFrom,osart.gueltig_bis as osArtValidTo
		  	FROM  
	    	   zb_best_schema_grp_xd osgrp, zb_best_schema_xd bestschema, zb_best_schema_artikel_xd osart, zb_projekte_xd pro, zb_projektartikel_xd proart,  
	    	   zb_projekt_art_vl_xd proartvl, zb_projekte_vl_xd provl, zb_best_schema_art_vl_xd osartvl, zb_best_schema_grp_vl_xd osgrpvl  
	    	   WHERE  
	    	   osart.best_schema_xd_id = bestschema.best_schema_xd_id  
	    	   AND bestschema.best_schema_grp_xd_id = osgrp.best_schema_grp_xd_id  
	    	   AND pro.projekt_xd_id = proart.projekt_xd_id  
	    	   AND proart.art_nr = osart.art_nr  
	    	   AND proart.var = osart.var  
	    	   AND proart.gebi_nr = osart.gebi_nr  
	    	   AND proartvl.projektartikel_xd_id = proart.projektartikel_xd_id  
	    	   AND proartvl.projekt_vl_xd_id = provl.projekt_vl_xd_id  
	    	   AND provl.projekt_xd_id = pro.projekt_xd_id  
	    	   AND osartvl.best_schema_artikel_xd_id = osart.best_schema_artikel_xd_id  
	    	   AND osartvl.best_schema_grp_vl_xd_id = osgrpvl.best_schema_grp_vl_xd_id  
	    	   AND osgrpvl.best_schema_grp_xd_id = osgrp.best_schema_grp_xd_id  
	    	   AND osgrpvl.vl_id = provl.vl_id  
	    	   AND  
	    	   ((trunc(sysdate) BETWEEN osart.gueltig_ab AND osart.gueltig_bis)  
	    	   OR (osart.gueltig_ab > trunc(sysdate)))  
	    	   AND  
	    	   ((trunc(sysdate) BETWEEN pro.zeitr_von AND pro.zeitr_bis)  
	    	   OR (pro.zeitr_von > trunc(sysdate)))  
	    	   AND  
	    	   ((trunc(sysdate) BETWEEN proart.gueltig_ab AND proart.gueltig_bis)  
	    	   OR (proart.gueltig_ab > trunc(sysdate)))  
	    	   AND  
	    	   ((trunc(sysdate) BETWEEN proartvl.gueltig_ab AND proartvl.gueltig_bis)  
	    	   OR (proartvl.gueltig_ab > trunc(sysdate)))  
	    	   AND (  
	    	   (bestschema.gueltig_ab BETWEEN pro.zeitr_von AND pro.zeitr_bis)  
	    	   OR  
	    	   (bestschema.gueltig_bis BETWEEN pro.zeitr_von AND pro.zeitr_bis)  
	    	   OR  
	    	   (bestschema.gueltig_ab <= pro.zeitr_von AND bestschema.gueltig_bis >= pro.zeitr_bis)  
	    	   )    
	    	   """

  val artInfoWithoutProjectQry =

    """	
		 	SELECT DISTINCT osart.art_nr as artNr, osart.var as varNr, osart.gebi_nr as gebiNr, null as projectName, null as proValidFrom, null as proValidTo, 
	    	 null as proArtValidFrom,null as proArtValidTo ,osgrp.best_schema_grp_bez as OSGroup, bestschema.best_schema_bez as OSName,bestschema.gueltig_ab as osValidFrom , bestschema.gueltig_bis as osValidTo,
		  		osart.gueltig_ab as osArtValidFrom, osart.gueltig_bis  as osArtValidTo
		  	
	    	 FROM
	    	 zb_best_schema_grp_xd osgrp, zb_best_schema_xd bestschema, zb_best_schema_artikel_xd osart, zb_best_schema_art_vl_xd osartvl, zb_best_schema_grp_vl_xd osgrpvl
	    	 WHERE
	    	 (osart.art_nr, osart.var, osart.gebi_nr) NOT IN (
	    	 SELECT projektartikel.art_nr, projektartikel.var, projektartikel.gebi_nr
	    	 FROM zb_projekte_xd projekt, zb_projektartikel_xd projektartikel, zb_projekt_art_vl_xd projektartvl, zb_projekte_vl_xd projektvl
	    	 WHERE projekt.projekt_xd_id = projektartikel.projekt_xd_id
	    	 AND projektartvl.projektartikel_xd_id = projektartikel.projektartikel_xd_id
	    	 AND projektartvl.projekt_vl_xd_id = projektvl.projekt_vl_xd_id
	    	 AND projektvl.projekt_xd_id = projekt.projekt_xd_id
	    	 AND ((trunc(sysdate) BETWEEN projekt.zeitr_von AND projekt.zeitr_bis)
			 OR (projekt.zeitr_von > trunc(sysdate)))
	    	 AND ((trunc(sysdate) BETWEEN projektartikel.gueltig_ab AND projektartikel.gueltig_bis)
			 OR (projektartikel.gueltig_ab > trunc(sysdate)))
	    	 AND ((trunc(sysdate) BETWEEN projektartvl.gueltig_ab AND projektartvl.gueltig_bis)
			 OR (projektartvl.gueltig_ab > trunc(sysdate)))
	    	 )
	    	 AND osart.best_schema_xd_id = bestschema.best_schema_xd_id
	    	 AND bestschema.best_schema_grp_xd_id = osgrp.best_schema_grp_xd_id
	    	 AND osartvl.best_schema_artikel_xd_id = osart.best_schema_artikel_xd_id
	    	 AND osartvl.best_schema_grp_vl_xd_id = osgrpvl.best_schema_grp_vl_xd_id
	    	 AND osgrpvl.best_schema_grp_xd_id = osgrp.best_schema_grp_xd_id
	    	 AND
	    	 ((trunc(sysdate) BETWEEN bestschema.gueltig_ab AND bestschema.gueltig_bis)
	    	 OR (bestschema.gueltig_ab > trunc(sysdate))) 
    """

  val artInAssortmentQuery =
    """
      SELECT DISTINCT proart.art_nr as artNr, proart.var as varNr, proart.gebi_nr as gebiNr,pro.projekt_name as projectName, pro.zeitr_von as proValidFrom,
    		pro.zeitr_bis as proValidTo, proart.gueltig_ab as proArtValidFrom,proart.gueltig_bis as proArtValidTo, null as OSGroup, 
		  	null as OSName,null as osValidFrom , null as osValidTo,null as osArtValidFrom,null as osArtValidTo
	    FROM zb_projekte_xd pro, zb_projektartikel_xd proart, zb_projekt_art_vl_xd proartvl, zb_projekte_vl_xd provl
	    	WHERE (proart.art_nr, proart.var, proart.gebi_nr)  NOT IN (
	    	SELECT DISTINCT artnr.art_nr, artnr.var, artnr.gebi_nr
	    	 FROM zb_best_schema_grp_xd gruppe, zb_best_schema_xd bestschema, zb_best_schema_artikel_xd artnr, zb_best_schema_art_vl_xd bestartvl, zb_best_schema_grp_vl_xd grpvl
	    	WHERE artnr.best_schema_xd_id = bestschema.best_schema_xd_id 
	    	AND bestschema.best_schema_grp_xd_id = gruppe.best_schema_grp_xd_id 
	    	AND bestartvl.best_schema_artikel_xd_id = artnr.best_schema_artikel_xd_id 
	    	AND bestartvl.best_schema_grp_vl_xd_id = grpvl.best_schema_grp_vl_xd_id 
	    	AND grpvl.best_schema_grp_xd_id = gruppe.best_schema_grp_xd_id 
	    	AND((trunc(sysdate) BETWEEN artnr.gueltig_ab AND artnr.gueltig_bis) 
	    	OR (artnr.gueltig_ab > trunc(sysdate)))) 	    	
	    	And pro.projekt_xd_id = proart.projekt_xd_id 
	    	AND proartvl.projektartikel_xd_id = proart.projektartikel_xd_id 
	    	AND proartvl.projekt_vl_xd_id = provl.projekt_vl_xd_id 
	    	AND provl.projekt_xd_id = pro.projekt_xd_id 
	    	AND ((trunc(sysdate) BETWEEN proart.gueltig_ab AND proart.gueltig_bis) 
	    	OR (proart.gueltig_ab > trunc(sysdate))) 
	    	AND ((trunc(sysdate) BETWEEN proartvl.gueltig_ab AND proartvl.gueltig_bis) 
	    	OR (proartvl.gueltig_ab > trunc(sysdate)))
      """
 val articleInfoQuery = """
SELECT distinct art.art_bez as artDesc,
art.gebi content_bundle,
art.sorten_text sorttext,
art.groessen_text sizetext, 
ZB150K01.getSubsysNr(art.art_nr, art.var, art.gebi_nr, ?, ?)  subsys
 FROM zb_artikel_view art
WHERE     1 = 1
and art.art_nr  = ?
and art.var     = ?
and art.gebi_nr = ?
and rownum = 1            
and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
"""
}