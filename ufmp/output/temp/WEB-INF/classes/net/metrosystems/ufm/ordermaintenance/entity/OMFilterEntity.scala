package net.metrosystems.ufm.ordermaintenance.entity

import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import scala.collection.mutable.ArrayBuffer

import scala.collection.JavaConversions.{ bufferAsJavaList, collectionAsScalaIterable }
/**
 * Entity which holds the information related to OMFilter criteria.
 */
@serializable
case class OMFilterEntity(var puar: Int,
  var assortment: String,
  var ordType: String,
  var dcNo: String,
  var ordDay: Date,
  var delDayFrom: Date,
  var delDayUntil: Date,
  var ordNos: String,
  var suppNos: String,
  var suppName: String,
  var artNos: String,
  var sgNr: String,
  var subSysNr: String,
  var artDesc: String,
  var merGroupId:String,
  var isrecievedOrders:Boolean=false,

  var selStId: String = "",
  var selStIdLi: ArrayBuffer[String] = ArrayBuffer(),
  var isNewDist: Boolean = false,
  var supNo: String = "",
  var supName: String = "",
  var orderView: String = ""
) {
   var _dcNos: ArrayBuffer[String] = ArrayBuffer[String]()
  def dcNos = _dcNos
  def dcNos_=(value: java.util.Collection[String]): Unit = {
    val tmp = ArrayBuffer[String]()
    tmp.appendAll(value)
    _dcNos = tmp
  }
  var _prmBC: String = ""
  var _disOrdTyp: String = ""
  var splitOrdAllowed: Boolean = false
  var puarId = 0
  var isPreferredSt: Boolean = false
  var artSelect: String = ART_ORD

  var isOrderSchemaBtnDis: Boolean = true
  var isOrderSchemaBtnEnable: Boolean = false
  var isOrderSchemaBtnValDis: Boolean = false
  var isOrderSchemaBtnValEnable: Boolean = false
  var isOSChk: Boolean = false
  var isNotifiedOrders: Boolean = false

  var assrtPuarDbList: Array[AssortmentEntity] = Array[AssortmentEntity]()
  var savedFilter: String = ""
  
  private var _isDistributionKey: Boolean = _

  var changedDelDay: Date = new Date
  def disOrdTyp = _disOrdTyp
  def disOrdTyp_=(s: String): Unit = {
    _disOrdTyp = s
    _disOrdTyp match {
      case STOC_TYP_UI      => ordType = STOC_TYP
      case STOC_DIST_TYP_UI => ordType = PRED_TYP
      case RUSH_TYP_UI      => ordType = RUSH_TYP
      case BBXD_TYP_UI      => ordType = BBXD_TYP
      case _                => ordType = STOC_TYP
    }
  }

  var dcDeldateMap = new HashMap[String, String]()

  def dcDeldateMapToString(dcDeldateMap: HashMap[String, String]): String = {
    var dcDeldatesString = new StringBuffer
    dcDeldateMap.foreach(
      ele =>
        {
          val dcDate = ele._1 + ":" + ele._2

          dcDeldatesString.append(dcDate)
          dcDeldatesString.append(",")

        })
    dcDeldatesString = dcDeldatesString.deleteCharAt(dcDeldatesString.length() - 1)
    println("--------------------" + dcDeldatesString.toString)
    dcDeldatesString.toString
  }

  private var loggedInUsrID = ""
  var assortNameIdMap: HashMap[String, Int] = HashMap()

  def getAssortmentID = {
    var assortId = 0L;
    if (assortment != null && !assortment.equals("")) {
      val assortOpt = assortNameIdMap.get(assortment)
      if (assortOpt != None) assortId = assortOpt.get
    }
    assortId
  }

  var _isSelect: String = "1"

  def isSelect = _isSelect
  def isSelect_=(name: String): Unit = {
    _isSelect = name
  }

  /* To get the where clause based on the selected filter values */
  def getWhereClause(): StringBuffer = {

    val resultQuery = new StringBuffer()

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
    if (assortment != null && !assortment.equals("")) {
      resultQuery.append(" AND zb.PROJEKT_VL_XD_ID in ( select zpv.PROJEKT_VL_XD_ID "
        + " from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp "
        + " where  zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID "
        + " and zp.status != \'CLO\'"
        + " and zp.PROJEKT_XD_ID = " + getAssortmentID
        + " )")
    }

    /*dcNo is given*/
    val allDcNO=dcNo.trim().split("[ ,;]+").mkString(",")
    if (dcNo != null && !dcNo.trim().equals("")) {
      resultQuery.append(" and zb.LAGER_LIEF_NR in ( " + allDcNO + ")")
    }

    /* order type  is given*/
    if (ordType != null && !ordType.trim().equals("")) {
      resultQuery.append(" and zb.BESTELL_TYP  = \'" + ordType + "\'")
    }

    /*ordDay  given*/
    if (ordDay != null) {
      resultQuery.append(" AND TRUNC(zb.BESTELL_DAT) = \'" + DateUtil.getQueryDate(ordDay) + "\'")
    }

    /*delDayFrom and DelDayUntil are given*/
    if (delDayFrom != null) {
      if (delDayUntil != null) {
        resultQuery.append(" AND TRUNC(zb.liefer_dat) between  \'" + DateUtil.getQueryDate(delDayFrom) + "\'" + " AND \'" + DateUtil.getQueryDate(delDayUntil) + "\'")
      } else {
        resultQuery.append(" AND TRUNC(zb.liefer_dat) >= \'" + DateUtil.getQueryDate(delDayFrom) + "\'")
      }
    } else if (delDayUntil != null) {
      resultQuery.append(" AND TRUNC(zb.liefer_dat) = \'" + DateUtil.getQueryDate(delDayUntil) + "\'")
    }

    /* additional filter  orders   given   */
    if (ordNos != null && !(ordNos.trim().equals(""))) resultQuery.append(" and zb.bestell_nr in (" + UFMUtils.doSplit(ordNos) + ") ")

    /* additional filter  suppNo   given   */
    if (suppNos != null && !(suppNos.trim().equals(""))) resultQuery.append(" and zb.lief_nr in (" + UFMUtils.doSplit(suppNos) + ") ")

    /* additional filter  suppName   given   */
    if (suppName != null && !suppName.trim().equals("")) {
      resultQuery.append(" and upper(ll.MATCH_NAME) LIKE \'" + suppName.trim().toUpperCase() + "\' ")
    }

    /* additional filter  articles   given   */
    if (artNos != null && !(artNos.trim().equals(""))) resultQuery.append(" and zlb.art_nr in (" + UFMUtils.doSplit(artNos) + ") ")

    resultQuery
  } //end of getWhereClause 
  
   def getWhereClauseForStockNotifiedorders(): StringBuffer = {

    val resultQuery = new StringBuffer()
    
    isNotifiedOrders match {
      case true => resultQuery.append(" and zb.bestell_status = \'" + STATUS_NOTIFIED + "\' ")
      case _ => {
        resultQuery.append(" AND zlb.artikel_status is not null ")
        resultQuery.append(" AND zb.bestell_status not in (\'" + STATUS_NEW + "\',\'" + STATUS_NOTIFIED + "\')  ")
                            
      }
    }
    resultQuery
   }

  /**
   * To know whether the article additional filter criteria is exists or not.
   */
  def isArtAddlFilterCriteriaExists(): Boolean = {
    var result = false

    (artNos != null && !(artNos.trim().equals(""))) match { case true => result = true; case false => /* Do nothing */ }
    (sgNr != null && !(sgNr.trim().equals(""))) match { case true => result = true; case false => /* Do nothing */ }
    (subSysNr != null && !(subSysNr.trim().equals(""))) match { case true => result = true; case false => /* Do nothing */ }
    (artDesc != null && !(artDesc.trim().equals(""))) match { case true => result = true; case false => /* Do nothing */ }

    result
  }

  /* OMSD: To get the where clause for NEW/EPR/EXP state of distributed articles   based on the selected filter values */
  def getOMSDEXPDistWhereClause(isAddlFilterReq: Boolean = true, projArtId: Int = -1): StringBuffer = {

    val resultQuery = new StringBuffer()

    /* This sub query will execute only when puar is not null 
      *  QC20275:Performance Imp 
     
    if (puar != 0) {
      resultQuery.append(" AND stoc.PROJEKT_VL_XD_ID in ( select zpv.PROJEKT_VL_XD_ID "
        + " from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp ,zb_eksg_xd ze"
        + " where  zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID "
        + " and zp.status != \'CLO\'"
        + " and zp.eksg_xd_id = ze.eksg_xd_id "
        + " and ze.eksg = " + puar
        + " )")
    }

    /* This sub query will execute only when projektID is not null */
    if (assortment != null && !assortment.equals("")) {
      resultQuery.append(" AND stoc.PROJEKT_VL_XD_ID in ( select zpv.PROJEKT_VL_XD_ID "
        + " from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp "
        + " where  zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID "
        + " and zp.status != \'CLO\'"
        + " and zp.PROJEKT_XD_ID = " + getAssortmentID
        + " )")
    }

 */
val dcnos=dcNo.trim().split("[ ,;]+").mkString(",")
    /*dcNo is given*/
    if (dcNo != null && !dcNo.trim().equals("")) resultQuery.append(" and stoc.LAGER_LIEF_NR in ( " + dcnos + ")")

    /* in case of new mode distribution order day is currrent day 
     * in case of exp mode distribution if order day is given then consider  order day 
     * */

    isNewDist match {
      case true => resultQuery.append(" AND TRUNC(dist.BESTELL_DAT) = \'" + DateUtil.getQueryDate(DateUtil.getDate("")) + "\'")
      case _ => {
        if (ordDay != null) resultQuery.append(" AND TRUNC(dist.BESTELL_DAT) = \'" + DateUtil.getQueryDate(ordDay) + "\'")
      }
    }

    /*delDayFrom and DelDayUntil are given*/
    isNewDist match {
      case true => {
        if (delDayFrom != null) resultQuery.append(" AND TRUNC(dist.liefer_dat) =  \'" + DateUtil.getQueryDate(delDayFrom) + "\' ")
      }
      case _ => {
        if (delDayFrom != null) {
          if (delDayUntil != null) {
            resultQuery.append(" AND TRUNC(dist.liefer_dat) between  \'" + DateUtil.getQueryDate(delDayFrom) + "\'" + " AND \'" + DateUtil.getQueryDate(delDayUntil) + "\'")
          } else {
            resultQuery.append(" AND TRUNC(dist.liefer_dat) >= \'" + DateUtil.getQueryDate(delDayFrom) + "\'")
          }
        } else if (delDayUntil != null) {
          resultQuery.append(" AND TRUNC(dist.liefer_dat) = \'" + DateUtil.getQueryDate(delDayUntil) + "\'")
        }
      }
    } // end of match

    if (isAddlFilterReq) addAddlFilterCriteria

    def addAddlFilterCriteria() = {
      /* additional filter  orders   given   */
      if (ordNos != null && !(ordNos.trim().equals(""))) resultQuery.append(" and stoc.bestell_nr in (" + UFMUtils.doSplit(ordNos) + ") ")

      /* additional filter  suppNo   given   */
      if (suppNos != null && !(suppNos.trim().equals(""))) resultQuery.append(" and stoc.lief_nr in (" + UFMUtils.doSplit(suppNos) + ") ")

      /* additional filter  suppName   given   */
      if (suppName != null && !suppName.trim().equals("")) resultQuery.append(" and upper(ll.MATCH_NAME) LIKE \'" + suppName.trim().toUpperCase() + "\' ")

      /* additional filter  articles   given   */
      if (artNos != null && !(artNos.trim().equals(""))) resultQuery.append(" and zbv.art_nr in (" + UFMUtils.doSplit(artNos) + ") ")
    } //end of addAddlFilterCriteria

    if (isNewDist) resultQuery.append(" and ( zbv.status_export_mdls in (\'" + STATUS_NEW + "\' ) or  zbv.status_export_store in (\'" + STATUS_NEW + "\' ) ) ")
    else resultQuery.append(" and  ( ( zbv.status_export_mdls in (\'" + STATUS_EPR + "\',\'" + STATUS_EXP + "\') or  zbv.status_export_store in (\'" + STATUS_EPR + "\',\'" + STATUS_EXP + "\' )   or  zbv.status in (\'" + STATUS_DEL + "\',\'" + STATUS_PRE_DEL + "\',\'" + STATUS_ADD + "\' ,\'" + STATUS_UPD + "\' ) )  or  ( ( akt_menge_1 +akt_menge_2+akt_menge_3+akt_menge_4) > 0 and ( zbv.status_export_mdls != \'" + STATUS_NEW + "\' or zbv.status_export_store  != \'" + STATUS_NEW + "\') )     ) ")

    if (isNewDist) {
      resultQuery.append(" and dist.bestell_typ in    (\'" + PRED_TYP + "\' ) ")
      if (projArtId != -1) resultQuery.append(" and zbv.projektartikel_xd_id = " + projArtId)
    } else {
      orderView match {
        case SELF_SERVICE_STOCK_ORDER_UI               => resultQuery.append(" and dist.bestell_typ = \'" + SSSO_TYP + "\'")
        case SELF_SERVICE_STOCK_ORDER_AND_STOC_DIST_UI => resultQuery.append(" and dist.bestell_typ in    (\'" + STAS_TYP + "\',\'" + PRED_TYP + "\',\'" + BBST_TYP + "\',\'" + SSSO_TYP + "\') ")
        case _                                         => resultQuery.append(" and dist.bestell_typ in    (\'" + STAS_TYP + "\',\'" + PRED_TYP + "\',\'" + BBST_TYP + "\') ") //STAS_TYP
      }
    }
    resultQuery
  } //end of getOMSDEXPDistWhereClause

  /* Where clause for fresh  distributed articles   based on the selected filter values */
  def getOMSDFreshDistWhereClause(isForAddArt: Boolean = false): StringBuffer = {

    val resultQuery = new StringBuffer()

    /* This sub query will execute only when puar is not null 
     *  QC20275:Performance Imp 
    if (puar != 0) {
      resultQuery.append(" AND stoc.PROJEKT_VL_XD_ID in ( select zpv.PROJEKT_VL_XD_ID "
        + " from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp ,zb_eksg_xd ze"
        + " where  zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID "
        + " and zp.status != \'CLO\'"
        + " and zp.eksg_xd_id = ze.eksg_xd_id "
        + " and ze.eksg = " + puar
        + " )")
    }

    
    
    /* This sub query will execute only when projektID is not null 
       QC20275:Performance Imp */
    if (assortment != null && !assortment.equals("")) {
      resultQuery.append(" AND stoc.PROJEKT_VL_XD_ID in ( select zpv.PROJEKT_VL_XD_ID "
        + " from zb_PROJEKTE_VL_XD zpv, zb_projekte_xd zp "
        + " where  zpv.PROJEKT_XD_ID = zp.PROJEKT_XD_ID "
        + " and zp.status != \'CLO\'"
        + " and zp.PROJEKT_XD_ID = " + getAssortmentID
        + " )")
    }
*/
val dcnos=dcNo.trim().split("[ ,;]+").mkString(",")
    /*dcNo is given*/
    if (dcNo != null && !dcNo.trim().equals("")) resultQuery.append(" and stoc.LAGER_LIEF_NR  in ( " + dcnos + ")")

    /*In case of  "new" mode,   need to fetch all the available stock order till the  delivery day*/
    if (delDayFrom != null) resultQuery.append(" AND TRUNC(stoc.liefer_dat) <= \'" + DateUtil.getQueryDate(delDayFrom) + "\'")

    if (!isForAddArt) addAddlFilterCriteria
    def addAddlFilterCriteria() = {
      /* additional filter  orders   given   */
      if (ordNos != null && !(ordNos.trim().equals(""))) resultQuery.append(" and stoc.bestell_nr in (" + UFMUtils.doSplit(ordNos) + ") ")

      /* additional filter  suppNo   given   */
      if (suppNos != null && !(suppNos.trim().equals(""))) resultQuery.append(" and stoc.lief_nr in (" + UFMUtils.doSplit(suppNos) + ") ")

      /* additional filter  suppName   given   */
      if (suppName != null && !suppName.trim().equals("")) resultQuery.append(" and upper(ll.MATCH_NAME) LIKE \'" + suppName.trim().toUpperCase() + "\' ")

      /* additional filter  articles   given   */
      if (artNos != null && !artNos.trim().equals("")) resultQuery.append(" and zlb.art_nr in (" + UFMUtils.doSplit(artNos) + ") ")
    }
    resultQuery
  } //end of getOMSDFreshDistWhereClause    

  /* Where clause for BBXD / RUSH orders */
  def getOMXDockWhereClause(isAddlFilterReq: Boolean = true): StringBuffer = {
    val resultQuery = new StringBuffer()

    /* This sub query will execute only when puar is not null 
    if (puar != 0) {
      resultQuery.append(" AND stoc.PROJEKT_XD_ID in ( select zp.PROJEKT_XD_ID  "
        + " from  zb_projekte_xd zp ,zb_eksg_xd ze"
        + " where 1=1 " 
        + " and zp.status != \'CLO\'"
        + " and zp.eksg_xd_id = ze.eksg_xd_id "
        + " and ze.eksg = " + puar
        + " )    ")
    }

*/

    /* This sub query will execute only when projektID is not null */
    /*if (assortment != null && !assortment.equals("")) {
      resultQuery.append(" AND  stoc.PROJEKT_XD_ID  = " + getAssortmentID + "  ")
    }*/

    /* in case of new mode distribution order day is currrent day 
     * in case of exp mode distribution if order day is given then consider  order day 
     * */

    isNewDist match {
      case true => resultQuery.append(" AND TRUNC(stoc.BESTELL_DAT) = \'" + DateUtil.getQueryDate(DateUtil.getDate("")) + "\'")
      case _ => {
        if (ordDay != null) resultQuery.append(" AND TRUNC(stoc.BESTELL_DAT) = \'" + DateUtil.getQueryDate(ordDay) + "\'")
      }
    }

    /*delDayFrom and DelDayUntil are given*/
    isNewDist match {
      case true => {
        if (delDayFrom != null) resultQuery.append(" AND TRUNC(stoc.liefer_dat) =  \'" + DateUtil.getQueryDate(delDayFrom) + "\' ")
      }
      case _ => {
        if (delDayFrom != null) {
          if (delDayUntil != null) {
            resultQuery.append(" AND TRUNC(stoc.liefer_dat) between  \'" + DateUtil.getQueryDate(delDayFrom) + "\'" + " AND \'" + DateUtil.getQueryDate(delDayUntil) + "\'")
          } else {
            resultQuery.append(" AND TRUNC(stoc.liefer_dat) >= \'" + DateUtil.getQueryDate(delDayFrom) + "\'")
          }
        } else if (delDayUntil != null) {
          resultQuery.append(" AND TRUNC(stoc.liefer_dat) = \'" + DateUtil.getQueryDate(delDayUntil) + "\'")
        }
      }
    } // end of match
    val dcnos=dcNo.trim().split("[ ,;]+").mkString(",")

    (isNewDist || isRushUpd || isBbxdType) match {
      case true => {
        if (dcNo != null && !dcNo.trim().equals("")) resultQuery.append(" and stoc.LAGER_LIEF_NR  in( " + dcnos + ")")
      }
      case _ => {
        if (dcNo != null && !dcNo.trim().equals("")) resultQuery.append(" and stoc.LAGER_LIEF_NR  = " + dcNo.toInt)
      }
    }

    /*dcNo is given*/
  //  if (dcNo != null && !dcNo.trim().equals("")) resultQuery.append(" and stoc.LAGER_LIEF_NR  in( " + dcnos + ")")

    if (isAddlFilterReq) addAddlFilterCriteria

    def addAddlFilterCriteria() = {
      /* additional filter  orders   given   */
      if (ordNos != null && !(ordNos.trim().equals(""))) resultQuery.append(" and stoc.bestell_nr in (" + UFMUtils.doSplit(ordNos) + ") ")

      isNewDist match {
        /*in case of rush new */
        case true => resultQuery.append(" and stoc.lief_nr = " + supNo.toInt + " ")
        /*in case of rush/bbxd maintenance */
        case _    => if (suppNos != null && !(suppNos.trim().equals(""))) resultQuery.append(" and stoc.lief_nr in (" + UFMUtils.doSplit(suppNos) + ") ")

      }

      /* additional filter  suppName   given   */
      // if (suppName != null && !suppName.trim().equals("")) resultQuery.append(" and upper(ll.MATCH_NAME) LIKE \'" + suppName.trim().toUpperCase() + "\' ")

      /* additional filter  articles   given   */
      if (artNos != null && !(artNos.trim().equals(""))) resultQuery.append(" and zbv.art_nr in (" + UFMUtils.doSplit(artNos) + ") ")
    } //end of addAddlFilterCriteria

    /*in new mode rush order will be displaced,but in export mode rush/bbxd orders will be displayed */

    isNewDist match {
      case true => {
        resultQuery.append(" and   stoc.bestell_status in (  \'" + STATUS_NEW + "\' , \'" + STATUS_NOTIFIED + "\'  ) ")
        resultQuery.append(" and stoc.bestell_typ = \'" + RUSU_TYP + "\'  ")
        resultQuery.append(" and ( zbv.status_export_mdls in (\'" + STATUS_NEW + "\' ) or  zbv.status_export_store in (\'" + STATUS_NEW + "\' ) ) ")

      }
      case _ => {
        if (isRushType) resultQuery.append("    and  stoc.bestell_status  in (  \'" + STATUS_EXP + "\'  , \'" + STATUS_PRE_DEL + "\',\'" + STATUS_DEL + "\' ,\'" + STATUS_DAT_UPD + "\' )  ")
        if (isBbxdType) resultQuery.append("    and  stoc.bestell_status  in ( \'" + STATUS_EXP + "\'  , \'" + STATUS_PRE_DEL + "\',\'" + STATUS_DEL + "\' ,\'" + STATUS_DAT_UPD + "\' )   ")
        if (isRushType) resultQuery.append(" and stoc.bestell_typ =\'" + RUSU_TYP + "\' ")
        if (isBbxdType) resultQuery.append(" and stoc.bestell_typ =\'" + BBSU_TYP + "\'  and dist.bestell_typ =\'" + BBST_TYP + "\'")

        if (isRushType) resultQuery.append(" and   ( zbv.status_export_mdls in (\'" + STATUS_EPR + "\',\'" + STATUS_EXP + "\',\'" + STATUS_WWS + "\' ) or  zbv.status_export_store in (\'" + STATUS_EPR + "\',\'" + STATUS_EXP + "\',\'" + STATUS_WWS + "\' )   )  ")
        if (isBbxdType) {
          resultQuery.append(" and   ( zbv.status_export_mdls in (\'" + STATUS_EPR + "\',\'" + STATUS_EXP + "\', \'" + STATUS_NEW + "\' ,\'" + STATUS_WWS + "\') or  zbv.status_export_store in (\'" + STATUS_EPR + "\',\'" + STATUS_EXP + "\', \'" + STATUS_NEW + "\' ,\'" + STATUS_WWS + "\')   )  ")
          resultQuery.append(" and   ( ( akt_menge_1) > 0  or  zbv.status in (\'" + STATUS_DEL + "\',\'" + STATUS_PRE_DEL + "\' ,\'" + STATUS_ADD + "\' ,\'" + STATUS_QU_UPD + "\' , \'" + STATUS_PR_UPD + "\',\'" + STATUS_EXP + "\',\'" + STATUS_PR_QU_UPD + "\' )     ) ")
        }
      }
    }
    (isNewDist && getDistributionKey) match {
      case true => resultQuery.append("")
      case false =>
    }
    resultQuery
  } //end of getOMXDockWhereClause    

  def getSalesOrdNoWhereClause: StringBuffer = {
    var resultQuery = new StringBuffer()
    resultQuery.append("  TO_NUMBER(SUBSTR(TO_CHAR( to_date( \'" + DateUtil.getCurrentDate + "\','yyyy-mm-dd' )   , 'YYYY'),0,3) || '000000000') ")
    resultQuery
  } // end of getExArtWhereClause

  /**
   * To get the delivery date, if  delDayUntil is empty it will give delDayFrom else delDayUntil
   */
  def getDelDate(): Date = (delDayUntil == null) match { case true => delDayFrom; case false => delDayUntil }

  /* To set the logged in user id */
  def loggedInUserID = loggedInUsrID
  def loggedInUserID_=(s: String): Unit = {
    loggedInUsrID = s
  }

  def prmBC = _prmBC
  def prmBC_=(s: String): Unit = {
    _prmBC = s
  }
  
  def getDistributionKey = _isDistributionKey
  def setDistributionKey_=(value: Boolean): Unit = {
    _isDistributionKey = value
  }

  /* Utility methods to know the type selection whether it is STOC or Stoc Dist.*/
  def isStocType: Boolean = _disOrdTyp match { case STOC_TYP_UI => true; case _ => false }
  def isStocDistType: Boolean = _disOrdTyp match { case STOC_DIST_TYP_UI => true; case _ => false }

  def isRushType: Boolean = _disOrdTyp match { case RUSH_TYP_UI => true; case _ => false }
  def isBbxdType: Boolean = _disOrdTyp match { case BBXD_TYP_UI => true; case _ => false }
  def isXDType: Boolean = (isRushType || isBbxdType)

  def isRushNew: Boolean = (isRushType && isNewDist)
  def isRushUpd: Boolean = (isRushType && !isNewDist)

  def isNewRequired: Boolean = (isStocDistType || isRushType)
  def isNotifiedOrdRequired : Boolean = (_disOrdTyp match { case STOC_TYP_UI => true; case "*" => true; case _ => false })
  def isStSearchRequired: Boolean = (isStocDistType || isXDType)
  def isSuppSearchRequired: Boolean = (isRushType)

  def getSupNo = (supNo != null && !supNo.trim.equals("")) match { case true => supNo.toInt; case false => 0 }

  /**
   * To check whether the given date is history or not.
   * The check preference as follows
   * 1. delDayFrom 2. delDayUntil 3. ordDay
   */
  def isHistoryDate: Boolean = {
    var result = false

    (delDayFrom != null && delDayUntil != null) match {
      case true => result = DateUtil.isHistoryDate(delDayFrom)
      case false => {
        if (delDayFrom != null) result = DateUtil.isHistoryDate(delDayFrom)
        else if (delDayUntil != null) result = DateUtil.isHistoryDate(delDayUntil)
        else if (ordDay != null) result = DateUtil.isHistoryDate(ordDay)
      }
    }

    result
  }
}
