package net.metrosystems.ufm.supplierassignment.entity

import java.lang.{ Boolean => JBoolean }
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import scala.collection.mutable.HashMap
import java.util.Date

@serializable
case class SADCEntity(var dcNo: Int) extends StateChange {

  var supplierMoq = 0f
  var supplierOrderFactor: JBoolean = false
  var dcName = ""
  var dcDelDate:Date=null
  var orderNo = 0f
  var stockOrderNo = 0l
  var supplierNo = 0
  var dcMoq = 0f
  var dcOrderFactor: JBoolean = false
  var isCalcRequired: JBoolean = false
  var isDcDelDayPastDate= false

  var _wishQuantity = 0f
  var _orderQuantity = 0f
  var _quantityGap = 0f
  var _stockOrderQuantity = 0f

  /** list of bbxd/paxd order */
  var _supplierList = ListBuffer[SAOrderEntity]()

  /**list of stock order */
  var _stockList = ListBuffer[SAOrderEntity]()

  var _stores = ListBuffer[SAStoreEntity]()

  var _dbStores = ListBuffer[SAStoreEntity]()

  /**Stock order and store distribution relation*/
  var _stkOrdMap = HashMap[String, ListBuffer[SAOrderEntity]]()

  /**Bbxd/paxd order and store distribution relation*/
  var _xdOrdMap = HashMap[String, ListBuffer[SAOrderEntity]]()
  
  var sperrStatus = -1
  var nwStockList = ListBuffer[SAAddStOrdRsltEntity]()

  def wishQuantity = _wishQuantity
  def orderQuantity = _orderQuantity
  def quantityGap = _quantityGap
  def stockOrderQuantity = _stockOrderQuantity
  
  def _sperrStatus ()={if (stores.filter(_.sperrStatus <2).isEmpty) 2 else 0}
  

  /**
   * To set the calculation fields related to the store
   */
  def evaluateCalcFields(): Unit = {
    /** To set it for dc's */
    _wishQuantity = stores.foldLeft(0f)(_ + _.wishQuantity)
    _orderQuantity = stores.foldLeft(0f)(_ + _.orderQuantity)
    _stockOrderQuantity = stores.foldLeft(0f)(_ + _.stkOrdQty)
    _quantityGap = (orderQuantity - wishQuantity)
  }

  /**
   * To get the change type of an Dc
   */
  override def getChangeType() = {
    if (isSupEntUpdated || isStockEntUpdated || isStoreEntUpdated)
      this.setChangeType(StateChangeType.UPDATE)
    else if (isSupEntAdded || isStockEntAdded)
      this.setChangeType(StateChangeType.ADD)
    this.changeType
  } //end of getChangeType

  def supplierList = _supplierList
  def supplierList_=(li: List[SAOrderEntity]): Unit = {
    _supplierList.clear()
    _supplierList.appendAll(li)
  }

  def stockList = _stockList
  def stockList_=(li: List[SAOrderEntity]): Unit = {
    _stockList.clear()
    _stockList.appendAll(li)
  }

  def stores = _stores
  def stores_=(lb: ListBuffer[SAStoreEntity]): Unit = {
    _stores.clear()
    _stores.appendAll(lb)
  }
  def dbStores = _dbStores
  def dbStores_=(lb: ListBuffer[SAStoreEntity]): Unit = {
    _dbStores.clear()
    _dbStores.appendAll(lb)
  }

  def stkOrdMap = _stkOrdMap
  def stkOrdMap_=(hm: HashMap[String, ListBuffer[SAOrderEntity]]): Unit = {
    _stkOrdMap.clear()
    _stkOrdMap.++=(hm)
  }

  def xdOrdMap = _xdOrdMap

  def xdOrdMap_=(hm: HashMap[String, ListBuffer[SAOrderEntity]]): Unit = {
    _xdOrdMap.clear()
    _xdOrdMap.++=(hm)
  }

  def addStore = (st: SAStoreEntity) => _stores.+=(st)

  def addStkOrdMap = (ordStMap: (String, ListBuffer[SAOrderEntity])) => _stkOrdMap.+=(ordStMap)

  /**check Status updated at store level*/
  def isSupEntUpdated = if (!supplierList.filter(_.getChangeType == StateChangeType.UPDATE).isEmpty) true else false //Bbxd or Paxd order entity

  /**check Status updated at store level*/
  def isStockEntUpdated = if (!stockList.filter(_.getChangeType == StateChangeType.UPDATE).isEmpty) true else false

  /**check Status updated at store level*/
  def isStoreEntUpdated = if (!stores.filter(_.getChangeType == StateChangeType.UPDATE).isEmpty) true else false

  /**check Status Added at store level*/
  def isSupEntAdded = if (!supplierList.filter(_.getChangeType == StateChangeType.ADD).isEmpty) true else false //Bbxd or Paxd order entity

  /**check Status Added at store level*/
  def isStockEntAdded = if (!stockList.filter(_.getChangeType == StateChangeType.ADD).isEmpty) true else false

  /**Clear the list buffers*/
  def clearLbs() = {
    _supplierList.clear()
    _stockList.clear()
    _stores.clear()
    _xdOrdMap.clear()
    _stkOrdMap.clear()
    _dbStores.clear()
  }

  /**Find the previous distribution order quantity */
  def getPreviousDist(ordEnty: SAOrderEntity): Float = {
    var pDist = 0f
    pDist += (ordEnty.orderType match {
      case "BBSU" | "DSD" => stockList.foldLeft(0f)(_ + _.orderQuantity) + supplierList.filter(_.supplierNo != ordEnty.supplierNo).foldLeft(0f)(_ + _.orderQuantity)
      case "STOC" => supplierList.foldLeft(0f)(_ + _.orderQuantity) + stockList.filter(_.orderNo.toInt != ordEnty.orderNo.toInt).foldLeft(0f)(_ + _.orderQuantity)
      case _ => 0f
    })
    pDist
  }
  /**
   * For each store verify whether there is a quantity gap <0
   * if so then it is not balanced overall and needs
   * user intervention for adjustment
   */

  def isQuantityGapBalanced = {
    quantityGap >= 0 && stores.forall(_.quantityGap >= 0)
  }
//TODO evaluate whether this method is useful as it is not used for display
  def quantityGapForDisplay() = {
    if (isQuantityGapBalanced) {
      quantityGap
    } else {    
      stores.filter(_.quantityGap<0).foldLeft(0f)(_ + _.quantityGap)
    }
  }

}