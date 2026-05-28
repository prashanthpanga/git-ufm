package net.metrosystems.ufm.supplierassignment.entity
import net.metrosystems.base.persistence.Persistable
import java.util.Date

@serializable
case class SAFilterEntity(var deliveryDaySID: Date, var deliveryDayDC: Date,
  var cutOffTime: Int, var orderDay: Date, var projektID: Int) extends Persistable[SAFilterEntity] {
  var storeGroup: String =""

  val tablename = "ZB_ASSORTMENT_FILTER_VIEW" 
}


