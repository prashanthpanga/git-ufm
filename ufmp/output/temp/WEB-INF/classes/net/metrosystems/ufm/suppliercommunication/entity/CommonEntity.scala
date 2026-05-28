package net.metrosystems.ufm.suppliercommunication.entity

import java.math.{BigInteger,BigDecimal}
import scala.reflect._
import java.util.Date
import scala.collection.JavaConversions._


@serializable
abstract class CommonEntity {
  @BeanProperty var articleNumber: Int = 0
  @BeanProperty var variantNumber: Int = 0
  @BeanProperty var bundleNumber: Int = 0
  @BeanProperty var subsysArticleNumber: BigInteger = null
  @BeanProperty var supplierPosition: Int = 0
  @BeanProperty var articleDescription: String = null
  @BeanProperty var variantDescription: String = null
  @BeanProperty var bundleDescription: String = null
  @BeanProperty var supplierNumber: Integer = 0
  @BeanProperty var orderDate: Date = null
  @BeanProperty var deliveryDate: Date=null
  @BeanProperty var orderStatus: String = null
  @BeanProperty var status: String = null
  @BeanProperty var oldQuantity: BigDecimal = null//previousOrderQuantity
  @BeanProperty var oldBuyingPrice: BigDecimal = null//previousOrderPriceUFM
  @BeanProperty var dcNumber: Int = 0
  @BeanProperty var slNumber: Int = 0
  @BeanProperty var slHierarchyNumber: BigInteger = null
  @BeanProperty var puar: BigInteger = null
  @BeanProperty var bundleDescriptionIntPart: Int = 0
  @BeanProperty var hierarchyNumber:Int =0
  @BeanProperty var supplierNumberDC:Int = 0
  @BeanProperty var splitType:String = null
  @BeanProperty var oldDeliveryDate:Date = null
 
}