package net.metrosystems.ufm.common.webservice.vto

import java.util.Date
import scala.collection.mutable.ListBuffer

case class DelDateUpdOrdPositionInfo(projectId: Long,
                                     orderNo: Long,
                                     tid: Long,
                                     suppNo: Int,
                                     dc: Int,
                                     puar: Int,
                                     orderDate: Date,
                                     deliveryDate: Date,
                                     orderType: String) {

  val linkedOrds = ListBuffer[DelDateUpdOrdPositionInfo]()
  val linkedOrdnrs = ListBuffer[Long]()
  var isOrdExistInList = false

}