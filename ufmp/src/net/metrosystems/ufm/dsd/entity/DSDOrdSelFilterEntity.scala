package net.metrosystems.ufm.dsd.entity

import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil

@serializable
case class DSDOrdSelFilterEntity( var sl: Int,
								  var puar: Int,
								  var sid: Int,
								  var sidName: String,
								  var sidWithName: String = "",
								  var delDay: Date,
								  //var ordDay: Date,
								  var supNo: String,
								  var supName: String,
								  var orderNo: String,
								  var artNos: String,
								  var subsysNos: String,
								  var artDesc: String,
								  var ordLst: String = "") {

  var userID = ""
  var tid: Long = 0
  var stHierLfd: Int = 0
  var vlHierLfd: Int = 0
  var delSplit: Int = 1
  var status: String = RootAppConstants.DSD_ORD_OPEN
  var dcNo: Int = 0
  var ordType: String = RootAppConstants.DSD_TYP
  var puarId: Int = 0
  var resend: Int = 0
  var isAddParamExist: Boolean = false
  var _disOrdTyp: String = ""
  var isNewDist: Boolean = false
  // var isFromSA: Boolean = false
  var stGroupId:String = null
  var execId:Long=0L
  
  def getClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
    if (sl != 0) resultQuery.append(" AND vl.vl = " + sl);

    if (delDay != null) {
      resultQuery.append(" AND sysdate+1 BETWEEN ma.gueltig_ab AND ma.gueltig_bis");

      resultQuery.append(" AND sysdate+1 BETWEEN vl.gueltig_ab AND vl.gueltig_bis");
    }
    resultQuery
  } //end of getClause

  def getInnerClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
    if (puar != 0) resultQuery.append("AND art.urb_eksg=" + puar)

    if (delDay != null) {
      resultQuery.append(" AND sysdate BETWEEN liallg.gueltig_ab AND liallg.gueltig_bis ");

      resultQuery.append(" AND sysdate+1 BETWEEN art.gueltig_ab AND art.gueltig_bis");

      resultQuery.append(" AND sysdate+1 BETWEEN var.gueltig_ab AND var.gueltig_bis");
    }

    if (supNo == null || supNo.trim.equals("")) {
      resultQuery.append(" ")
    } else if (supNo.contains("=") || supNo.contains("<") || supNo.contains(">")) {
      resultQuery.append(" AND li.lief_nr= " + supNo.trim())
    } else {
      resultQuery.append(" AND li.lief_nr IN( " + UFMUtils.doSplit(supNo) + ")")
    }

    if (supName == null || supName.trim.equals("")) {
      resultQuery.append(" ")
    } else {
      resultQuery.append(" AND li.match_name LIKE '" + supName.trim() + "'")
    }
    resultQuery.append("GROUP BY li.lief_nr, li.match_name ");

    resultQuery
  } //end of getInnerClause

  def getWhereClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
    /**puar is given*/
    if (puarId != 0) resultQuery.append(" AND zb.eksg_xd_id = " + puarId)
    /**store hier_lfd is given	 */
    if (stHierLfd != 0) resultQuery.append(" AND zb.hier_lfd = " + stHierLfd)
    /** supp no  is   given	 */
    if (supNo != null && !supNo.trim().equals("")) {
      resultQuery.append(" AND zb.lief_nr = " + supNo)
    }
    /** order type  is given*/
    if (ordType != null && !ordType.trim().equals("")) {
      resultQuery.append(" AND zb.BESTELL_TYP  = \'" + ordType + "\'")
    }
    /**ordDay  is taken as today*/
    if (!DateUtil.isPastDate(delDay)) {
      //In server it taken the previous day as order day, for checking purpose only
      log.info(" Order day in getWhereClause : " + DateUtil.today)
      resultQuery.append(" AND TRUNC(zb.BESTELL_DAT) = \'" + DateUtil.getQueryDate(DateUtil.today) + "\'")
    }
    /**delDay is given*/
    if (delDay != null) {
      resultQuery.append(" AND TRUNC(zb.liefer_dat) = \'" + DateUtil.getQueryDate(delDay) + "\'")
    }
    resultQuery
  }

  def getOrdWhereClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
    /** order type  is given*/
    if (ordType != null && !ordType.trim().equals("")) {
      resultQuery.append(" AND zb.BESTELL_TYP  = \'" + ordType + "\'")
    }
    /**order no is given*/
    if (orderNo != null && !orderNo.trim.equals("")) resultQuery.append(" AND zb.bestell_nr =" + orderNo.toLong)
    resultQuery
  }

  def getDsdOrdNo(): StringBuffer = {
    var resultQuery = new StringBuffer()
    /**order no is given*/
    if (orderNo != null && !orderNo.trim.equals("")) resultQuery.append(" and zb.bestell_nr =" + orderNo.toLong)
    resultQuery
  }

  def getDsdOrdsListClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
    /**if delivery day is past date , shows only EXP status records */
    //In server it taken the previous day as order day, for checking purpose only
    log.info(" Order day in getDsdOrdsListClause : " + DateUtil.today)
    /** IM20792168-DSD shows the past orders
     * If delivery day is today or in future then all order for that delivery day need to show
     * irrespective of order day */
    //if (DateUtil.isPastDate(delDay)) resultQuery.append(" and upper(zb.bestell_status)='EXP'") 
    resultQuery.append(" order by zb.bestell_dat desc, zb.bestell_status desc")
    resultQuery
  }
}//end of DSDOrdSelFilterEntity
