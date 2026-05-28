package net.metrosystems.ufm.suppliercommunication.entity

import scala.reflect._
import java.math.BigInteger
import java.util.Date
import scala.collection.mutable.ListBuffer
import scala.collection.JavaConversions._

@serializable
case class OrderEntity extends CommonEntity {
  @BeanProperty var preOrderID: Long = 0L
  @BeanProperty var preOrderNumber: BigInteger = null
  @BeanProperty var projectXDSalesLineID: Long = 0l
  @BeanProperty var plannedDeliveryDate: Date = null
  @BeanProperty var orderArticleList: java.util.List[OrderArticleEntity] = null
  @BeanProperty var deliveryDayHeader: String = null
  @BeanProperty var supplierBlockingCode: Int = 0
  @BeanProperty var faxStatus: String = null
  @BeanProperty var projectXD: ProjectEntity = null //project object required here
  @BeanProperty var actualPreOrderNumber: BigInteger = null
  @BeanProperty var isVTOService: Boolean = false
  
 
  /**  Get The OrderArticleList Of OrderEntity*/
  
  def _getOrderArticleList(): ListBuffer[OrderArticleEntity] = {
    orderArticleList = getOrderArticleList
    if (orderArticleList == null) orderArticleList = new java.util.ArrayList[OrderArticleEntity]()
    ListBuffer.empty.++=(orderArticleList.toList)
  }
  
  /**  Set The Order Article List of OrderEntity*/
  
  def _setOrderArticleList(p_orderArticleData: ListBuffer[OrderArticleEntity]) = {
    setOrderArticleList(prepareJavaList(p_orderArticleData.toList))
  }
 
  /**Add Order ArticleList of OrderEntity*/
  
  def addOrderArticleList(p_orderArticleData: OrderArticleEntity) {
    if (getOrderArticleList == null)
      orderArticleList = new java.util.ArrayList[OrderArticleEntity]()
    getOrderArticleList().+=(p_orderArticleData);
  }

  implicit def prepareJavaList(stList: List[OrderArticleEntity]) =
    seqAsJavaList(stList.map(stEnty => stEnty: OrderArticleEntity))

}