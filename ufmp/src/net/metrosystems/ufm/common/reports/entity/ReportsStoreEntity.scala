package net.metrosystems.ufm.common.reports.entity

import net.metrosystems.base.util.StateChange
import scala.reflect.BeanProperty
import java.math.BigDecimal
/**
 * Entity that holds the store information as a property in ReportsRsltEntity
 */
@serializable
case class ReportsStoreEntity(	@BeanProperty var storeNumber: Int,
								@BeanProperty var storeName: String,
								@BeanProperty var toBeStore: BigDecimal,
								@BeanProperty var asIsStore: BigDecimal) extends StateChange {
  
  
  
  

}