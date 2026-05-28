package net.metrosystems.ufm.common.calc
import scala.collection.immutable.HashMap
import scala.collection.mutable.ListBuffer

/*
 * as we have a N to M Relation between DeliveryDate and QuantityInfo, we have to check 
 */
class SuppQuantityInfo(val suppID: Int) {

  val deliveryDates: HashMap[String, QuantityInfo] = HashMap()
  val quantityInfoList: scala.collection.mutable.ListBuffer[QuantityInfo] = ListBuffer()

  def addDeliveryDayQuntityInfo(delDate: String, moq: Short, multiFactor: Boolean) {
    // first check if a correspondign QuantityInfo is already there and create a new one if necessary
    val quantityInfo = new QuantityInfo(moq, multiFactor)
    val reference = quantityInfoList.find(_ == quantityInfo).getOrElse(
      {
        quantityInfoList.+=:(quantityInfo);
        quantityInfo
      })
    // put that refecn inot the List of deiveryDates...
    deliveryDates.+((delDate, reference))
  }

  def find(date: String) = {
    val res = deliveryDates.get(date).get
    (res.moq, res.multiFactor)
  }
}