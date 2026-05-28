package net.metrosystems.ufm.articleosproinfo.entity

import java.util.Date
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity

@serializable
case class AOSPInfoEntity(var artNr: Int,
						  var varNr: Int,
						  var bdleNr: Int,
						  var project: String ,
						  var proValidFrom: Date,
						  var proValidTo: Date,
						  var proArtValidFrom: Date,
						  var proArtValidTo: Date,
						  var OSGroup: String,
						  var orderSchema: String,
						  var OSValidFrom: Date,
						  var OSValidTo: Date,
						  var OSArtValidFrom: Date,
						  var OSArtValidTo: Date) {
  
  var projectValidity = ""
  var proArtValidity = ""
  var OSGroupValidity = ""
  var OSArtValidity = ""
  
  var sg_no:Int = 0
  var subSysNo:Int    = 0
  var size_text:String = ""
  var sort_text:String = ""
  var art_desc: String = ""
  var cbb:Int = 0
}


@serializable
case class AOSPSelEntity(var artNrs: String) {

  def getWhereClause() = {
    var resultQuery = new StringBuffer()
    var articles = if (artNrs != null) artNrs else ""
    resultQuery.append(" AND osart.art_nr IN (" + UFMUtils.doSplit(articles) + ") ")
    resultQuery.append("  ORDER BY osart.art_nr, osart.var, osart.gebi_nr, osart.gueltig_ab,pro.zeitr_von ")
    resultQuery
  }
  def getWhereClauseWithOutProject() = {
    var resultQuery = new StringBuffer()
    var articles = if (artNrs != null) artNrs else ""
    resultQuery.append(" AND osart.art_nr IN (" + UFMUtils.doSplit(articles) + ") ")
    resultQuery.append("  ORDER BY osart.art_nr, osart.var, osart.gebi_nr, osart.gueltig_ab  ")
    resultQuery
  }
  def getWhereOnlyIntProject() = {
    var resultQuery = new StringBuffer()
    var articles = if (artNrs != null) artNrs else ""
    resultQuery.append(" AND proart.art_nr IN (" + UFMUtils.doSplit(articles) + ") ")
    resultQuery.append(" ORDER BY proart.art_nr, proart.var, proart.gebi_nr,pro.projekt_name, pro.zeitr_von,pro.zeitr_bis")
    resultQuery
  }
}