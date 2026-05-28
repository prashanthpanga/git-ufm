package net.metrosystems.ufm.supplierassignment.entity

import java.lang.{ Boolean => JBoolean }
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType

@serializable
case class SAStoreEntity(var sid: Int,
  var storeName: String,
  var storeHierLfd: Int) extends StateChange {

  var id = 0 // Only Used to save stores in DB

  var soll_menge_1 = 0f
  /*var soll_menge_2 = 0f
  var soll_menge_3 = 0f
  var soll_menge_4 = 0f*/
  var dcNo = 0
  var storeComment = ""
  var _wishQuantity = 0f
  var _orderQuantity = 0f
  var _quantityGap = 0f
  var _stockOrderQuantity = 0f
  var stOrdNr1 = 0l
  var stOrdPos1 = 0l
  //transactionId
  var tid = 0l
  var _fixed: JBoolean = false
  var fixedDBValue: JBoolean = false

  var isIslandStore = false  //will be used to identify whether it is Island store or not
  var storeGroupId = -1 
  
  var OIQty = 0f
  
  var _storeStock = 0f
  var sperrStatus = -1
  
  var standardSales = 0f 
  var promoSales = 0f 
  var openOrdersToday = 0f 
  var openOrdersFuture = 0f


  def storeStock = _storeStock
  def storeStock_=(f: Float): Unit = {
		_storeStock = f
  }
  
  def fixed = _fixed
  def fixed_=(isFixed: JBoolean): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _fixed = isFixed
  }

  var _dsdOrderList = ListBuffer[SAOrderEntity]()

  var _supplierList = ListBuffer[SAOrderEntity]() //BBXD & PAXD List

  var _stockList = ListBuffer[SAOrderEntity]()

  /**
   * To set the calculation fields related to the store
   */
  def evaluateCalcFields(): Unit = {
    /** To set it for orders */
    _wishQuantity = soll_menge_1 //+ soll_menge_2 + soll_menge_3 + soll_menge_4)
    _stockOrderQuantity = sumStocQty
    _orderQuantity = (sumDSDQty + sumSuppQty + sumStocQty)
    _quantityGap = (orderQuantity - wishQuantity)
  }

  def wishQuantity = _wishQuantity
  def orderQuantity = _orderQuantity
  def quantityGap = _quantityGap
  def stkOrdQty = _stockOrderQuantity

  def sumDSDQty = _dsdOrderList.foldLeft(0f)(_ + _.orderQuantity)
  def sumSuppQty = _supplierList.foldLeft(0f)(_ + _.orderQuantity)
  def sumStocQty = _stockList.foldLeft(0f)(_ + _.orderQuantity)

  def stockList = _stockList
  def stockList_=(lb: List[SAOrderEntity]): Unit = {
    _stockList.clear()
    _stockList.appendAll(lb)
  }

  def supplierList = _supplierList
  def supplierList_=(lb: List[SAOrderEntity]): Unit = {
    _supplierList.clear()
    _supplierList.appendAll(lb)
  }

  def dsdOrdList = _dsdOrderList
  def dsdOrdList_=(li: List[SAOrderEntity]): Unit = {
    _dsdOrderList.clear()
    _dsdOrderList.appendAll(li)
  }

  def addSupp = (supp: SAOrderEntity) => _supplierList.+=(supp)

  def addStock = (stock: SAOrderEntity) => _stockList.+=(stock)

  def addDsdOrd = (dsdOrd: SAOrderEntity) => _dsdOrderList.+=(dsdOrd)

  /**
   * To get the change type of an store
   */
  override def getChangeType() = {
    if (!supplierList.filter(_.getChangeType == StateChangeType.UPDATE).isEmpty || !stockList.filter(_.getChangeType == StateChangeType.UPDATE).isEmpty)
      this.setChangeType(StateChangeType.UPDATE)
    this.changeType
  } //end of getChangeType

  def clearLbs() = {
    _supplierList.clear()
    _stockList.clear()
    _dsdOrderList.clear()
  }

  def isStFixedChange = !(fixed == fixedDBValue)

  /**Find the previous distribution order quantity */
  def getPreviousDist(orderEntity: SAOrderEntity): Float = {
    var pDist = 0f
    pDist += (orderEntity.orderType match {
      case "BBSU" | "DSD" => sumStocQty + supplierList.filter(_.supplierNo != orderEntity.supplierNo).foldLeft(0f)(_ + _.orderQuantity) //+ sumDSDQty Christiane observation
      case "STOC" => sumSuppQty + stockList.filter(_.orderNo.toInt != orderEntity.orderNo.toInt).foldLeft(0f)(_ + _.orderQuantity) // + sumDSDQty
      case _ => 0f
    })
    pDist
  }
  
  

}

