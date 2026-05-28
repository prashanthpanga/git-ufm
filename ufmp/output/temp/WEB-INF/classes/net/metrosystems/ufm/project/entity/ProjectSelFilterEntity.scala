package net.metrosystems.ufm.project.entity

import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.common.masterdata.EksgVo

@serializable
case class ProjectSelFilterEntity(var _new: Boolean,
  var open: Boolean,
  var inWork: Boolean,
  var inPrep: Boolean,
  var closed: Boolean,
  var selDay: Date,
  var proName: String) {

  var userID = ""
  var userRole = ListBuffer[Int]()
  var resPuars: List[EksgVo] = null

  def getOuterClause(seqNumber: BigDecimal): StringBuffer = {
    var resultQuery = new StringBuffer()
    /**validFrom && validUntil is given */
    if (seqNumber != null) {
      resultQuery.append(" AND   p2.projekt_xd_id = " + seqNumber)
    }
    resultQuery
  } //end of getInnerClause

  def getInnerClause(modalEntity: ProjectEntity, seqNumber: BigDecimal): StringBuffer = {
    var resultQuery = new StringBuffer()
    /**validFrom && validUntil is given */
    if (modalEntity.validFrom != "" && modalEntity.validUntil != "") {
      resultQuery.append(" AND (to_date('" + DateUtil.getQueryDate(modalEntity.validFrom) + "') BETWEEN p.zeitr_von AND p.zeitr_bis or to_date('" + DateUtil.getQueryDate(modalEntity.validUntil) + "') BETWEEN p.zeitr_von AND p.zeitr_bis) ")
      resultQuery.append(" AND (to_date('" + DateUtil.getQueryDate(modalEntity.validFrom) + "') BETWEEN pa.gueltig_ab AND pa.gueltig_bis or to_date('" + DateUtil.getQueryDate(modalEntity.validUntil) + "') BETWEEN pa.gueltig_ab AND pa.gueltig_bis or (pa.gueltig_ab > to_date('" + DateUtil.getQueryDate(modalEntity.validFrom) + "') AND pa.gueltig_bis < to_date('" + DateUtil.getQueryDate(modalEntity.validUntil) + "'))) ")
      resultQuery.append(" AND p.projekt_xd_id != " + seqNumber + ")")
    }
    resultQuery
  } //end of getInnerClause

  def getWhereClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
    /**puar is given*/
    val statusLs = buildCommaSeparatedString
    if (statusLs != "") resultQuery.append("and pro.status in (" + statusLs + ")")
    if (userRole.contains(UserRole.SC) || userRole.contains(UserRole.CM)||userRole.contains(UserRole.READ)) {
      val puarsLs = buildCommaSeparatedString4Puars
      log.debug("Responsible puars:" + puarsLs)
      if (puarsLs != "") resultQuery.append(" and eksg.eksg in (" + puarsLs + ")")
    }

    resultQuery
  } //end of getWhereClause

  def buildCommaSeparatedString(): String = {
    var statusLs = new StringBuffer()
    /**Assortment status new*/
    if (_new) statusLs.append(" '" + RootAppConstants.NEW + "' ,")
    /**Assortment status open*/
    if (open) statusLs.append(" '" + RootAppConstants.OPEN + "' ,")
    /**Assortment status inWork*/
    if (inWork) statusLs.append(" '" + RootAppConstants.INWORK + "' ,")
    /**Assortment status inPrep*/
    if (inPrep) statusLs.append(" '" + RootAppConstants.IN_PREPARATION + "' ,")
    /**Assortment status closed*/
    if (closed) statusLs.append(" '" + RootAppConstants.CLOSED + "' ,")

    statusLs.toString().substring(0, statusLs.length() - 1)
  }

  def buildCommaSeparatedString4Puars(): String = {
    if (resPuars == null || resPuars.isEmpty) "0"
    else {
      val puarLs = new StringBuffer()
      resPuars.foreach(ele => {
        puarLs.append(" '" + ele.eksg + "' ,")
      })
      puarLs.toString().substring(0, puarLs.length() - 1)
    }
  }

} //end of ProjectSelFilterEntity
