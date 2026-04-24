package net.metrosystems.ufm.supplierassignment.entity

import java.lang.{ Boolean => JBoolean }
import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil.getDate
import net.metrosystems.base.util.DateUtil.getQueryDate
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.DateUtil
import scala.collection.JavaConversions._
import scala.collection.mutable.HashMap

@serializable
case class SASelFilterEntity(var projektID: Int,
  var assrtName: String,
  var puar: Int,
  var orderDay: Date,
  var deliveryDaySID: String, //Date string 
  var cutOffTime: String,
  var artWithQuant: JBoolean,
  var storesWithQuant: JBoolean,
  var quantityGap: String,
  var sgNo: String,
  var artNo: String,
  var subSysNo: String,
  var artDesc: String,
  var merGroupId:String,
  var supp: String,
  var deliveryDayDC: Date) {
  var userID = ""
  var status = ""
  var proValidFrom: Date = null
  var proValidUntill: Date = null
  var isSplitAllowed = false   //if assortment is allowed to split, and this will be true, used for confirmation msg to create split order.
  var storeGroupID: Option[Int] = None
  var storeGroupName: String = ""
  var assortType:Int=0
  var saAssortExpStatus:Int=0
  var isFromOI:Boolean = false
  var dcDeldateMap= new HashMap[Int,String]()
  var pageNo:Int=0
  
  def dcDeldateMapToString(dcDeldateMap:HashMap[Int,String]):String={
    var dcDeldatesString = new StringBuffer
    dcDeldateMap.foreach(
        ele=>
          {
          val dcDate= ele._1+":"+ele._2
                   
          dcDeldatesString.append(dcDate)
          dcDeldatesString.append(",")
            
          })
          dcDeldatesString = dcDeldatesString.deleteCharAt(dcDeldatesString.length() - 1)
          println("--------------------"+ dcDeldatesString.toString)
          dcDeldatesString.toString
  }

  def getWhereClause(isLastClause: Boolean, proArtId: Long = 0, check:Boolean) = {
    val resultQuery = new StringBuffer()

    (!isLastClause) match {
      case true => (cutOffTime == "1" || cutOffTime == "2") match {
        case true => resultQuery.append("AND s.erste_zweite_lief_kz in(?)")
        case _ => resultQuery.append("AND s.erste_zweite_lief_kz in(?,?) ")
      }
      case false => ""
    }

    (artNo != null && !artNo.equals("")) match {
      case true => resultQuery.append(" AND pa.art_nr in(" + setInputParam(artNo) + ")")
      case _ => resultQuery.append(" AND ? = 1 ") // Criteria will not contribute to the search, It is only here to ensure that the bind variable is used.
    }
    
    (check && supp != null && !supp.equals("")) match {
      case true => resultQuery.append(" AND o.lief_nr  in(" + setInputParam(supp) + ")")
      case _ => resultQuery.append(" AND ? = 1 ")
    }
    
    (subSysNo != null && !subSysNo.equals("")) match { 
      case true => isLastClause match {
        case true => resultQuery.append(" AND oa.subsys_art_nr  in(" + setInputParam(subSysNo) + ")")
        case false => resultQuery.append(" AND sa.subsys_art_nr in(" + setInputParam(subSysNo) + ")")
      }
      case _ => resultQuery.append(" AND ? = 1 ")
    }
    
    
    (storeGroupID.isDefined) match {
      case true => isLastClause match {
        case false => resultQuery.append(" AND s.status = \'" + storeGroupID.get + "\' " )
        case true => resultQuery.append(" AND o.status = \'" + storeGroupID.get + "\' " )
      }
      case _ => isLastClause match {
        case false => resultQuery.append(" AND s.status is Null")
        case true => resultQuery.append(" AND o.status is Null")
      }
        
        //resultQuery.append(" AND s.status is Null")
    }

    /*(supp != null && !supp.equals("")) match {
      case true => resultQuery.append(" AND o.lief_nr  in(" + setInputParam(supp) + ")")
      case _ => resultQuery.append(" AND ? = 1 ")
    }*/

    (proArtId != 0) match {
      case true => resultQuery.append(" and pa.projektartikel_xd_id = ?")
      case _ => resultQuery.append(" AND ? = 1 ")
    }
    
//    (storeGroupID.isDefined) match {      
//      case true => resultQuery.append(" and  gr.bkz_grp_xd_id   = " + storeGroupID.get)
//	  case _    => resultQuery.append(" AND 1 = 1 ")        
//    }
    (check==false && supp != null && !supp.equals("")) match {
      case true => isLastClause match{
        case true=>resultQuery.append(" and oa.art_nr ||oa.var||oa.gebi_nr in ( select art_nr ||var||gebi_nr from zb_temp_artvargebi  )")
        case false=>resultQuery.append(" and sa.art_nr ||sa.var||sa.gebi_nr in ( select art_nr ||var||gebi_nr from zb_temp_artvargebi  )")
      }
      case _ => ""
    }
    resultQuery
  }

  def setInputParam(strParam: String) = {
    val wordsArray = strParam.trim().split("[ ,;]+")
    var inputs = ""
    val x = wordsArray.toList
    if (wordsArray.size > 1) { wordsArray.foreach(ele => { inputs = inputs + "?," }); inputs = inputs.dropRight(1) } else inputs = "?"
    inputs
  }

}