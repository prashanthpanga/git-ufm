package net.metrosystems.ufm.vkpricemaintenance.entity

import java.util.Date
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ArrayBuffer

case class VKPMFilterEntity(var projektID: Long,
                            var puar: Int,
                            var assrtName: String,
                            var storeGroupName: String,
                            var dcNr: String,
                            var _dcList: ArrayBuffer[String] = ArrayBuffer[String](),
                            var sgNo:String,
                            var artNo: String,
                            var artDesc: String,
                            var storeGroupId:Int,
                            var varNo:String,
                            var isAllArticles:Boolean=false,
                            var merchGrp: String,
                            var isDcTreeHide:Boolean=false) {

  val ordDay = DateUtil.today
  var userId = ""
  var gebi_Nr=0

  var isFromSTAS=false
  
  var isFromSA=false
  var pageNo:Int=0
  var paramNaviMap=""
  
  /** To get/set the required dcList  */
  def dcList = _dcList
  def dcList_=(value: ArrayBuffer[String]): Unit = {
    val tmp = ArrayBuffer[String]()
    tmp.appendAll(value)
    _dcList = tmp
  }

  def getWhereClause4CS() = {
    val resultQuery = new StringBuffer()
    (artNo != null && !artNo.equals("")) match {
      case true => resultQuery.append(" AND zlb.art_nr in(" + setInputParam(artNo) + ")")
      case _    => resultQuery.append(" ") // Criteria will not contribute to the search, It is only here to ensure that the bind variable is used.
    }
     (varNo != null && !varNo.equals("")) match {
      case true => resultQuery.append(" AND zlb.var in(" + setInputParam(varNo) + ")")
      case _    => resultQuery.append(" ") // Criteria will not contribute to the search, It is only here to ensure that the bind variable is used.
    }
    (projektID != 0) match {
      case true => resultQuery.append(" and stoc.projekt_xd_id = " + projektID)
      case _    => resultQuery.append("")
    }

    resultQuery
  }

  def getWhereClause4BBXD() = {
    val resultQuery = new StringBuffer()
    (artNo != null && !artNo.equals("")) match {
      case true => resultQuery.append(" AND zbv.art_nr in(" + setInputParam(artNo) + ")")
      case _    => resultQuery.append(" ") // Criteria will not contribute to the search, It is only here to ensure that the bind variable is used.
    }
    (varNo != null && !varNo.equals("")) match {
      case true => resultQuery.append(" AND zlb.var in(" + setInputParam(varNo) + ")")
      case _    => resultQuery.append(" ") // Criteria will not contribute to the search, It is only here to ensure that the bind variable is used.
    }
    (projektID != 0) match {
      case true => resultQuery.append(" and stoc.projekt_xd_id = " + projektID)
      case _    => resultQuery.append("")
    }

    resultQuery
  }

  def setInputParam(strParam: String) = {
    val wordsArray = strParam.trim().split("[ ,;]+")
    var inputs = ""
    val x = wordsArray.toList
    if (wordsArray.size > 1) { wordsArray.foreach(ele => { inputs = inputs + ele + "," }); inputs = inputs.dropRight(1) } else inputs = strParam
    inputs
  }

}