package net.metrosystems.ufm.orderinfo.entity

import java.util.Date
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ArrayBuffer
import scala.collection.JavaConversions.{ bufferAsJavaList, collectionAsScalaIterable }

case class OrderInfoFilterEntity(var orderDayFrom: Date, var orderDayUntil: Date, var delDayFrom: Date,
                                 var DelDayUntil: Date, var supplier: String,
                                 var dc: String,
                                 var artNr: String, var subArtNr: String,
                                 var selStId: String, var selhId: String,
                                 var _dcList: ArrayBuffer[String] = ArrayBuffer[String](),
                                 var selHIdLi: ListBuffer[Int] = ListBuffer(),
                                 var selStIdLi: ListBuffer[Int] = ListBuffer()) {
  /** To get/set the required dcList  */
  def dcList = _dcList
  def dcList_=(value: java.util.Collection[String]): Unit = {
    val tmp = ArrayBuffer[String]()
    tmp.appendAll(value)
    _dcList = tmp
  }

}
               