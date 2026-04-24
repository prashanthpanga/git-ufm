package net.metrosystems.ufm.stockassignment.entity
import net.metrosystems.base.persistence.Persistable
import java.util.Date

@serializable
case class StockAssignFilterEntity (var deliveryDaySID: Date, var deliveryDayDC: Date, 
    var cutOffTime: Int, var orderDay: Date, var projektID: Int) extends Persistable[StockAssignFilterEntity] {
    
	val tablename = "ZB_ASSORTMENT_FILTER_VIEW"
}


