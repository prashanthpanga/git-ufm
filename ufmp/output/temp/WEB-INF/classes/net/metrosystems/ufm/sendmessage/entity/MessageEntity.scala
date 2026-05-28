package net.metrosystems.ufm.sendmessage.entity

import scala.collection.mutable.ListBuffer
import java.util.Date
import scala.collection.mutable.ArrayBuffer
import scala.collection.JavaConversions.bufferAsJavaList
import net.metrosystems.base.util.DateUtil
import java.util.ArrayList

case class MessageEntity(
  var puarList: ArrayBuffer[String] = ArrayBuffer[String](), //  puar list
  var targetedPuars:Set[Int]= Set[Int](),
  var to: String,
  var isStore: Boolean = true,
  var isBuyers: Boolean = true,
  var selStId: String = "",
  var selStIdLi: ListBuffer[Int] = ListBuffer(),
  var priority: String,
  var relaventUntil: Date,
  var headLine: String,
  var message: String) {

  var isStSearchRequired = true
   var messageId=0
  def toJsonObject(fromUser:String)= {
    var puarEntityList: java.util.ArrayList[Puar] = new java.util.ArrayList[Puar]()
    if(isBuyers)puarEntityList.addAll(puarList.map(ele => (Puar(ele, "false"))))
    var storesList: java.util.ArrayList[Store] = new java.util.ArrayList[Store]()
    val stList = selStId.split(",").map(ele => (Store(ele, "false"))).toBuffer
    if(isStore)storesList.addAll(stList)
    targetedPuars=puarList.map(ele=>ele.toInt).toSet
    var targetPuars = new java.util.ArrayList[TargetPuar]()
    val targetPuarList = targetedPuars.map(ele => (TargetPuar(ele.toString))).toBuffer
    targetPuars.addAll(targetPuarList)

    val prio = priority match {
      case "low"    => "1"
      case "medium" => "2"
      case "high"   => "3"
    }
    JsonMessageEntity(messageId, puarEntityList,targetPuars, isBuyers.toString, isStore.toString(), DateUtil.formatDate(relaventUntil),
      storesList, prio, headLine, message, fromUser)
  }

  
  
}

/*case class RecentMessageEntity(
  var date: String,
  var priority: String,
  var headLine: String)
  {
   def getSignalCodeForQuantityGap: Byte = priority match {
    case "1" => 1
    case "3" => 2
    case "2" => 8
    case _   => 1
  }
  }*/