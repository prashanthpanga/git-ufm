package net.metrosystems.ufm.common.util.articlesearch.entity

import scala.annotation.serializable
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.common.util.articlesearch.ArtSearchUtil._
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.base.util.DateUtil._
import java.util.Date

/**
 * Filter entity which holds the required parameters for article search.
 */
@serializable
case class ArtFilterEntity(var sgNo: String = "", var artNo: String = "", var desc: String = "", var varNo: String = "",var merchGrp:String="", var searhParent: String = "") {
  var puar: Int = _
  var parentParam: Option[Any] = None
  var selOrdNo:String = _ 
  var dt:Date = new Date()
  var isCheckReq = true

  /**
   * To set the specific parameters for search the articles.
   */
  def loadSpecificParams(parentParams: ArtSearchParentParamEntity) = {
    searhParent match {
      case x if (x.equals(OMScreen_SO) || x.equals(OMScreen_SD) || x.equals(OMScreen_RU) || x.equals(OMScreen_BBXD)) => {
        puar_=(parentParams.puar)
        dt_=(parentParams.dt)
      }	 
	  case x if (x.equals(ProArtScreen)) => {
        puar_=(parentParams.puar)
        if (parentParams.parentParam != None) this.parentParam = parentParams.parentParam
      }
	  case x if(x.equals(SuppAssignScreen)) => {
	    puar_=(parentParams.puar)
        if (parentParams.parentParam != None) this.parentParam = parentParams.parentParam
        this.isCheckReq_=(false)
	  }
    
    case x if (x.equals(PreOrderingScreenEnum)) => {
        puar_=(parentParams.puar)
        if (parentParams.parentParam != None) this.parentParam = parentParams.parentParam
      }
      case _ => log.debug("The required clause for a given parent:" + searhParent + " is not found")
    }
  }

  /**
   * To set the dynamic parameters for search the articles.
   */
  def loadDynamicParams(parentParams: ArtSearchParentParamEntity) = {
    searhParent match {
      case x if (x.equals(OMScreen_SO) || x.equals(OMScreen_SD) || x.equals(OMScreen_RU) || x.equals(OMScreen_BBXD)) => {
        if (parentParams.parentParam != None) { this.parentParam = parentParams.parentParam }
      }
      case x if (x.equals(ProArtScreen)) => {} //Nothing is done          
      case _ => log.debug("The required clause for a given parent:" + searhParent + " is not found")
    }
  }

  /**
   * To get the dynamic where clause.
   */
  def getWhereClause(): StringBuffer = {
    var resultClause = new StringBuffer()
    searhParent match {
      case OMScreen_SO => resultClause = getClause
      case OMScreen_SD => resultClause = getOMSDWhereClause
      case OMScreen_RU => resultClause = getClause
      case OMScreen_BBXD => resultClause = getClause   
      case ProArtScreen => resultClause = getClause
      case PreOrderingScreenEnum => resultClause = getClause
      case _ => log.debug("The required clause for a given parent:" + searhParent + " is not found")
    }
    resultClause
  }

  /**
   * Helper method for getWhereClause
   */
  private def getClause(): StringBuffer = {
    var clause = new StringBuffer()
    if (artNo == null || artNo.trim.equals("")) {
      clause.append(" ")
    } else if (artNo.contains("=") || artNo.contains("<") || artNo.contains(">")) {
      clause.append(" and av.art_nr " + artNo.trim())
    } else {
      clause.append(" and av.art_nr IN (" + UFMUtils.doSplit(artNo) + ")")
    }

    if (desc == null || desc.trim.equals("")) {
      clause.append(" ")
    } else {
      clause.append(" and av.art_bez LIKE '" + desc + "'")
    }

    if (varNo == null || varNo.trim.equals("")) {
      clause.append(" ")
    } else if (varNo.contains("=") || varNo.contains("<") || varNo.contains(">")) {
      clause.append(" and av.var " + varNo.trim())
    } else {
      clause.append(" and av.var IN (" + UFMUtils.doSplit(varNo) + ")")
    }

    if (sgNo == null || sgNo.trim.equals("")) {
      clause.append(" ")
    } else if (sgNo.contains("=") || sgNo.contains("<") || sgNo.contains(">")) {
      clause.append(" and av.sg_nummer " + sgNo.trim())
    } else {
      clause.append(" and av.sg_nummer IN (" + UFMUtils.doSplit(sgNo) + ")")
    }
    
    if (puar != 0 || searhParent.equalsIgnoreCase(ProArtScreen)||searhParent.equalsIgnoreCase(PreOrderingScreenEnum)) clause.append(" AND av.eksg = " + puar)

    clause
  }

  /* To get the where clause based on the selected filter values for OMSD*/
  private def getOMSDWhereClause(): StringBuffer = {
    val resultQuery = new StringBuffer()
    val filterEnty = parentParam.get.asInstanceOf[OMFilterEntity]
    		
    
    /* This sub query will execute only when puar is not null */
    if (puar != 0) {
      resultQuery.append(" AND zb.PROJEKT_VL_XD_ID in ( select zpv.PROJEKT_VL_XD_ID "
        + " from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp ,zb_eksg_xd ze"
        + " where  zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID "
        + " and zp.status != \'CLO\'"
        + " and zp.eksg_xd_id = ze.eksg_xd_id "
        + " and ze.eksg = " + puar
        + " )")
    }

    /* This sub query will execute only when projektID is not null */
    if (filterEnty.assortment != null && !filterEnty.assortment.equals("")) {
      resultQuery.append(" AND zb.PROJEKT_VL_XD_ID in ( select zpv.PROJEKT_VL_XD_ID "
        + " from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp "
        + " where  zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID "
        + " and zp.status != \'CLO\'"
        + " and zp.PROJEKT_XD_ID = " + filterEnty.getAssortmentID
        + " )")
    }
    
    //artNo is given
    if (artNo == null || artNo.trim.equals("")) {
      resultQuery.append(" ")
    } else if (artNo.contains("=") || artNo.contains("<") || artNo.contains(">")) {
      resultQuery.append(" and zlb.art_nr " + artNo.trim())
    } else {
      resultQuery.append(" and zlb.art_nr IN (" + UFMUtils.doSplit(artNo) + ")")
    }
    
    //varNo is given
    if (varNo == null || varNo.trim.equals("")) {
      resultQuery.append(" ")
    } else if (varNo.contains("=") || varNo.contains("<") || varNo.contains(">")) {
      resultQuery.append(" and zlb.var " + varNo.trim())
    } else {
      resultQuery.append(" and zlb.var IN (" + UFMUtils.doSplit(varNo) + ")")
    }

    //dcNo is given
    if (filterEnty.dcNo != null && !filterEnty.dcNo.trim().equals("")) {
      resultQuery.append(" and zb.LAGER_LIEF_NR  = " + filterEnty.dcNo.toInt)
    }

    //delDayFrom is given
    if (filterEnty.delDayFrom != null)
      resultQuery.append(" and zb.liefer_dat <= \'" + getQueryDate(filterEnty.delDayFrom) + "\'")

    resultQuery

  } //end of getWhereClause	

  def eksgClause: StringBuffer = { val resultQuery = new StringBuffer(); resultQuery.append(" AND av.eksg = " + puar) }

  /**
   * To check whether the given criteria is valid or no.
   */
  def isValidCriteria(): Boolean = {
    if ((sgNo == null || sgNo.trim.equals("")) && (artNo == null || artNo.trim.equals("")) && (desc == null || desc.trim.equals(""))) false else true
  }
  
  def isValidCriteriaForXD():Boolean = {
   if ((isForRU || isForBBXD) && (selOrdNo == null || selOrdNo.trim().isEmpty())) false else true
  }

  def isForSO: Boolean = searhParent.equalsIgnoreCase("OMScreen_SO")
  def isForSD: Boolean = searhParent.equalsIgnoreCase("OMScreen_SD")
  def isForRU: Boolean = searhParent.equalsIgnoreCase("OMScreen_RU")
  def isForBBXD: Boolean = searhParent.equalsIgnoreCase("OMScreen_BBXD")
}