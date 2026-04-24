package net.metrosystems.ufm.suppliercommunication.entity

import java.util.Date
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.HashMap
import java.text.SimpleDateFormat

//In place of CommunicationParameterVO, use this class
case class SCFilterEntity(var ordType: String, parentView: String,
  var reqcomment: Boolean = true) {
  var cutoffTime: Int = _
  var deliveryDate: Date = null
  var ordDate: Date = null
  var slHierNo: Int = 0 //sales line hlfd number
  var projectID: Long = 0
  //var projectName: String = _
  var puar: Int = 0
  var dcNo: Int = 0
  var dcNos: String=""
  var ordNoInCondition: String = ""
  //UFM-531 supplier Exchange for OMSO for new generated stock orders
  var ordNoInCondition4Stock:String = ""
  var ordNoInCondition4StockSupEx:String = ""
  var slNo: Int = 0 //sales line number
  var delDateUntil: Date = null
  var corrDelDateDC: Date = null
  var expNo: String = ""
  var mode: String = ""
  var storeHierNo: Integer = _ //store hlfd number 
  var sid: Integer = _ //store number
  var sidName: String = _ //store name
  var reqAdlMailAdrses = false
  var supNo: Int =_
  var isSplitAllowed:Boolean = _ 
  var selStGroupId = ""
  var isReportForAllArticles = false
  var isDeliveryDateUpdate = false
  var isResendOnly:Boolean = _
  var isBBXDDSDSupplier = false
  var isFromAutoExport = false
  var isFromPreOrder = false
  var isFromFileUpload =false
  var DelDateDC: Date = null
  var preOrderID:Int =0
  var supList: String= ""  
  // 0 -> not exported, 1-> export running, 2-> export done 
  var saAssortExpStatus = 0
  var dcDeldateForDcs= ""
   var dcDeldateForDcMap=new  HashMap[Int,Date]()
  var userID = ""
  var omStockOrderNotifyFlag = false

  def dcDeldateForDcsStrToMap(dcDeldateForDcs:String): HashMap[Int,Date]={
    var dcDeldateMap= new HashMap[Int,Date]()
    
   val xx= dcDeldateForDcs.split(',')
   xx.foreach ( ele => {
     var dc=""
     var delDate =""
    
     val xy=ele.split(':')
    dc= xy(0)
    delDate= xy(1)
    //2019-02-21
     
val date=  DateUtil.df.parse(delDate)
    dcDeldateMap.+=(dc.toInt ->  date)
    
   })
    
    
    dcDeldateMap
      }
  
  
  /**Get Where Clause*/
    
  def getWhereClause(): StringBuffer = {
    var resultQuery = new StringBuffer()

    if (ordType != null && ordType == RootAppConstants.BBXD_TYP) {
     
      resultQuery.append(" AND stoc.bestell_typ = '" + RootAppConstants.BBSU_TYP + "' ")
      resultQuery.append(" AND dist.bestell_typ = '" + RootAppConstants.BBST_TYP + "' ")
      
      
    } else if (ordType != null && ordType == RootAppConstants.RUSH_TYP) {
     if(!isFromPreOrder){
      resultQuery.append(" AND stoc.bestell_typ = '" + RootAppConstants.RUSU_TYP + "' ")
      resultQuery.append(" AND dist.bestell_typ = '" + RootAppConstants.RUST_TYP + "' ")
     }else{
       resultQuery.append(" AND stoc.bestell_typ = '" + RootAppConstants.RUSU_TYP + "' ")
      resultQuery.append(" AND dist.bestell_typ = '" + RootAppConstants.RUST_TYP + "' ")
      resultQuery.append(" AND stoc.markt_bestell_xd_id = '" + preOrderID + "' ")
     }
    }
   

    if (cutoffTime != 0) {
      if (cutoffTime == 3) {
        resultQuery.append(" AND (dist.erste_zweite_lief_kz = 1 OR dist.erste_zweite_lief_kz = 2) ");
      } else {
        resultQuery.append(" AND dist.erste_zweite_lief_kz = " + cutoffTime);
      }
    }

    parentView match {
      case RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW => {
        selStGroupId.nonEmpty match {
          case true => resultQuery.append(" AND stoc.status = '" + selStGroupId + "' ")
          case false => resultQuery.append(" AND stoc.status is Null")
        }
      }
      case _ => /*nothing to do */
    }

    if (ordDate != null) resultQuery.append(" AND TRUNC(dist.bestell_dat) = \'" + DateUtil.getQueryDate(ordDate) + "\'");

    if (projectID != 0) resultQuery.append(" AND stoc.projekt_xd_id = " + projectID);

    if (deliveryDate != null) resultQuery.append(" AND TRUNC(stoc.liefer_dat) = \'" + DateUtil.getQueryDate(deliveryDate) + "\'");

    if (puar != 0) resultQuery.append(" AND eksg.eksg = " + puar);

    if (dcNo != 0) resultQuery.append(" AND dist.lager_lief_nr = " + dcNo);
    if (dcNos != "") resultQuery.append(" AND dist.lager_lief_nr in ( " + dcNos+")");

    if (supNo != 0) resultQuery.append(" AND stoc.lief_nr = " + supNo);

     var s: Set[String] = Set()
    if (ordNoInCondition != null && ordNoInCondition.size > 0) {
      val li = ordNoInCondition.split(",")
      li.foreach(ele => {
        if (ele != "0") s += ele
      })
      val orderNum = s.mkString(",")
      if (orderNum != null && orderNum.size > 0) resultQuery.append(" AND stoc.bestell_nr IN (" + orderNum + ")")
    }
    resultQuery
  }

  /**Get the RUSH and BBXD Update data */

  def getRushBbxdUpdt(): StringBuffer = {
    var resultQuery = new StringBuffer()

    if (isResendOnly) {
      resultQuery.append(" AND ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) >= 0 " +
        "  AND (stoc.bestell_status IN ('EXP','DEL','PRE_DEL') AND NVL(zbv.status,' ') IN('EXP','DEL','PRE_DEL',' ')) " +
        " AND stoc.bestell_nr IN (" + ordNoInCondition + ")) ")
    } else {
      resultQuery.append(" AND stoc.bestell_status IN (' ")
      if (ordType == RootAppConstants.BBXD_TYP_UPDT) {
        resultQuery.append("ORDERED")
        resultQuery.append(" ' ,' ")
      }
      resultQuery.append("EXP_MDLS")
      resultQuery.append("',")
      resultQuery.append("'EXP_TD")
      resultQuery.append("',")
      resultQuery.append("'PRE_DEL")
      resultQuery.append("',")
      resultQuery.append("'DAT_UPD")
      resultQuery.append("',")
      resultQuery.append("'EXP")
      resultQuery.append("') ")
      resultQuery.append(" AND (((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) >= 0 AND zbv.status = '" + RootAppConstants.STATUS_QU_UPD + "') ")
      resultQuery.append(" OR ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) > 0 AND zbv.status = '" + RootAppConstants.STATUS_PR_UPD + "') ")
      resultQuery.append(" OR ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) >= 0 AND zbv.status = '" + RootAppConstants.STATUS_PR_QU_UPD + "') ")
      resultQuery.append(" OR ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) > 0 AND zbv.status = '" + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_QUANTITY_UPDATED + "') ")
      resultQuery.append(" OR ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) > 0 AND zbv.status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "') ")
      resultQuery.append("OR  stoc.bestell_status = '" + RootAppConstants.STATUS_DAT_UPD + "'")
      resultQuery.append(" OR ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) = 0 AND zbv.status = '" + RootAppConstants.STATUS_PRE_ORDER_PRE_DEL_UPDATED + "')) ")

    }
    resultQuery.append(" ORDER BY lief.lief_nr ")
    resultQuery
  }
  
  
  
   def getRushBbxdUpdt4Extra(): StringBuffer = {
    var resultQuery = new StringBuffer()

    if (isResendOnly) {
      resultQuery.append(" AND ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) >= 0 " +
        "  AND (stoc.bestell_status IN ('EXP','DEL','PRE_DEL') AND NVL(zbv.status,' ') IN('EXP','DEL','PRE_DEL',' ')) " +
        " AND stoc.bestell_nr IN (" + ordNoInCondition + ")) ")
    } else {
      resultQuery.append(" AND stoc.bestell_status IN (' ")
      if (ordType == RootAppConstants.BBXD_TYP_UPDT) {
        resultQuery.append("ORDERED")
        resultQuery.append(" ' ,' ")
      }
      resultQuery.append("EXP_MDLS")
      resultQuery.append("',")
      resultQuery.append("'EXP_TD")
      resultQuery.append("',")
      resultQuery.append("'PRE_DEL")
      resultQuery.append("',")
      resultQuery.append("'DAT_UPD")
      resultQuery.append("',")
      resultQuery.append("'EXP")
      resultQuery.append("') ")
      resultQuery.append(" AND (((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) >= 0 AND zbv.status = '" + RootAppConstants.STATUS_QU_UPD + "') ")
      resultQuery.append(" OR ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) > 0 AND zbv.status = '" + RootAppConstants.STATUS_PR_UPD + "') ")
      resultQuery.append(" OR ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) >= 0 AND zbv.status = '" + RootAppConstants.STATUS_PR_QU_UPD + "') ")
      resultQuery.append(" OR ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) > 0 AND zbv.status = '" + RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_QUANTITY_UPDATED + "') ")
      resultQuery.append(" OR ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) > 0 AND zbv.status = '" + RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED + "') ")
      resultQuery.append("OR  stoc.bestell_status = '" + RootAppConstants.STATUS_DAT_UPD + "'")
      resultQuery.append(" OR ((zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) = 0 AND zbv.status = '" + RootAppConstants.STATUS_PRE_ORDER_PRE_DEL_UPDATED + "')) ")

    }
    resultQuery.append(" ORDER BY stoc.lief_nr ")
    resultQuery
  }
 
  /** Update the data for based on Conditions*/
  
  def getWhereClauseUpdt(): StringBuffer = {
    var resultQuery = new StringBuffer()

    resultQuery.append(" AND dist.projekt_vl_xd_id = proj_vl.projekt_vl_xd_id ")
    resultQuery.append(" AND proj_vl.vl_id = vl.vl_id ")
    resultQuery.append(" AND vl.hier_lfd = " + slHierNo)
    resultQuery.append(" AND eksg.eksg = " + puar)

    if (ordType != null && ordType == RootAppConstants.BBXD_TYP_UPDT) {
      resultQuery.append(" AND stoc.bestell_typ = '" + RootAppConstants.BBSU_TYP + "' ")
      resultQuery.append(" AND dist.bestell_typ = '" + RootAppConstants.BBST_TYP + "' ")
    } else if (ordType != null && ordType == RootAppConstants.RUSH_TYP_UPDT) {
      resultQuery.append(" AND stoc.bestell_typ = '" + RootAppConstants.RUSU_TYP + "' ")
      resultQuery.append(" AND dist.bestell_typ = '" + RootAppConstants.RUST_TYP + "' ")
    }

    if (ordDate != null) resultQuery.append(" AND dist.bestell_dat = \'" + DateUtil.getQueryDate(ordDate) + "\'")
    if (deliveryDate != null && delDateUntil == null) resultQuery.append(" AND stoc.liefer_dat = \'" + DateUtil.getQueryDate(deliveryDate) + "\' ")
    if (deliveryDate != null && delDateUntil != null) resultQuery.append(" AND stoc.liefer_dat >= \'" + DateUtil.getQueryDate(deliveryDate) + "' AND stoc.liefer_dat <= \'" + DateUtil.getQueryDate(delDateUntil) + "\' ")
    if (dcNo != 0) resultQuery.append(" AND dist.lager_lief_nr = " + dcNo)
    if (dcNos != "") resultQuery.append(" AND dist.lager_lief_nr in ( " + dcNos+")")
    if((ordType == RootAppConstants.RUSH_TYP_UPDT || ordType == RootAppConstants.BBXD_TYP_UPDT) && (supList !=null && !supList.equals(""))) resultQuery.append("  And stoc.lief_nr in ( " + supList+")");
    resultQuery
  }
  
  /**Get Pre Order based on Stock*/
  
  def getPreOrdWhereClause(): StringBuffer = {
    var resultQuery = new StringBuffer()

    if (supNo != 0) resultQuery.append(" AND lief.lief_nr =  " + supNo);

    if (reqcomment == RootAppConstants.REQ_COMMENT_TRUE) {
      resultQuery.append(" AND stoc.lief_nr = lief.lief_nr")
      resultQuery.append(" AND stoc.bestell_nr IN (" + ordNoInCondition + ")")
      resultQuery.append(" AND stoc.tid = zlb.tid")
      if(omStockOrderNotifyFlag) resultQuery.append(" AND ( NVL(zlb.bestell_menge,0) >= 0  or  zlb.ARTIKEL_STATUS = '" + RootAppConstants.STATUS_PRE_DEL + "' )")
      else resultQuery.append(" AND ( NVL(zlb.bestell_menge,0) >  0  or  zlb.ARTIKEL_STATUS = '" + RootAppConstants.STATUS_PRE_DEL + "' )")
      resultQuery.append(" AND stoc.bestell_nr IN (" + ordNoInCondition + ")")
      
    }

    resultQuery.append(" ORDER BY lief.lief_nr")

    resultQuery

  }
 
  //UFM-531 supplier Exchange for OMSO for new generated stock orders
  def getPreOrdWhereClause4Stock(): StringBuffer = {
    var resultQuery = new StringBuffer()

    if (supNo != 0) resultQuery.append(" AND lief.lief_nr =  " + supNo);

    if (reqcomment == RootAppConstants.REQ_COMMENT_TRUE) {
      resultQuery.append(" AND stoc.lief_nr = lief.lief_nr")
      resultQuery.append(" AND stoc.bestell_nr IN (" + ordNoInCondition4Stock + ")")
      resultQuery.append(" AND stoc.tid = zlb.tid")
      resultQuery.append(" AND ( NVL(zlb.bestell_menge,0) > 0  or  zlb.ARTIKEL_STATUS = '" + RootAppConstants.STATUS_PRE_DEL + "' )")
      resultQuery.append(" AND stoc.bestell_nr IN (" + ordNoInCondition4Stock + ")")
      
    }

    resultQuery.append(" ORDER BY lief.lief_nr")

    resultQuery

  }

  def getPreOrderExtraQuery(): StringBuffer = {
    var resultQuery = new StringBuffer()

    resultQuery.append(" AND stoc.lief_nr = lief.lief_nr")
    resultQuery.append(" AND stoc.tid = zlb.tid")
    resultQuery.append(" AND stoc.bestell_nr IN (" + ordNoInCondition4StockSupEx + ")")

    resultQuery.append(" ORDER BY lief.lief_nr")

    resultQuery

  }
 
 
 def getPreOrdWhereClause4Extra(): StringBuffer = {
    var resultQuery = new StringBuffer()

    if (supNo != 0) resultQuery.append(" AND stoc.lief_nr =  " + supNo);

    if (reqcomment == RootAppConstants.REQ_COMMENT_TRUE) {
      resultQuery.append(" AND stoc.bestell_nr IN (" + ordNoInCondition + ")")
      resultQuery.append(" AND stoc.tid = zlb.tid")
      if(omStockOrderNotifyFlag)resultQuery.append(" AND ( NVL(zlb.bestell_menge,0) >=0  or  zlb.ARTIKEL_STATUS = '" + RootAppConstants.STATUS_PRE_DEL + "' )")
      else resultQuery.append(" AND ( NVL(zlb.bestell_menge,0) > 0  or  zlb.ARTIKEL_STATUS = '" + RootAppConstants.STATUS_PRE_DEL + "' )")
      resultQuery.append(" AND stoc.bestell_nr IN (" + ordNoInCondition + ")")
      
    }

    resultQuery.append(" ORDER BY stoc.lief_nr")

    resultQuery

  }
 
 
/*query for correcting the reqcommint 4 false case*/
 
 def getPreOrdWhereClause4ExtraCorrection(): StringBuffer = {
    var resultQuery = new StringBuffer()

    if (supNo != 0) resultQuery.append(" AND lief.lief_nr =  " + supNo);

    if (reqcomment == RootAppConstants.REQ_COMMENT_TRUE) {
      resultQuery.append(" AND stoc.bestell_nr IN (" + ordNoInCondition + ")")
      resultQuery.append(" AND stoc.tid = zlb.tid")
      resultQuery.append(" AND ( NVL(zlb.bestell_menge,0) > 0  or  zlb.ARTIKEL_STATUS = '" + RootAppConstants.STATUS_PRE_DEL + "' )")
      resultQuery.append(" AND stoc.bestell_nr IN (" + ordNoInCondition + ")")
      
    }

    resultQuery.append(" ORDER BY lief.lief_nr")

    resultQuery

  }
 
  /**  Get Pre Order for Updated based Stock Order*/
  
  def getPreOrdWhereClauseForUpdate(): StringBuffer = {
    var resultQuery = new StringBuffer()

    if (reqcomment == RootAppConstants.REQ_COMMENT_TRUE) resultQuery.append(" stoc.kommentar as supcomment, stoc.bestell_nr as ordNo ")

    resultQuery
  }
 
  /**Get Pre Updated Query */
  
  def getPreUpdtQry(): StringBuffer = {
    var resultQuery = new StringBuffer()

    if (ordDate != null) resultQuery.append(" AND stoc.bestell_dat = \'" + DateUtil.getQueryDate(ordDate) + "\'")
    if (dcNo != 0) resultQuery.append(" AND stoc.lager_lief_nr = " + dcNo)
    if (dcNos != "") resultQuery.append(" AND stoc.lager_lief_nr in ( " + dcNos+")");
    if (deliveryDate != null && delDateUntil == null) resultQuery.append(" AND stoc.liefer_dat = \'" + DateUtil.getQueryDate(deliveryDate) + "\'")
    if (deliveryDate != null && delDateUntil != null) resultQuery.append(" AND stoc.liefer_dat >= \'" + DateUtil.getQueryDate(deliveryDate) + "\' AND stoc.liefer_dat <= \'" + DateUtil.getQueryDate(delDateUntil) + "\' ")

    resultQuery
  }
  	
  /**Get PAXD Supplier Order no*/
  
    def getPaxdSupOrdNo(): StringBuffer = {
    var resultQuery = new StringBuffer()
    if (cutoffTime == 3) resultQuery.append("AND (dist.erste_zweite_lief_kz = 1 OR dist.erste_zweite_lief_kz = 2)")
    else if (cutoffTime < 3) resultQuery.append("AND dist.erste_zweite_lief_kz = '" + cutoffTime + "' ")
    resultQuery
  }
}

