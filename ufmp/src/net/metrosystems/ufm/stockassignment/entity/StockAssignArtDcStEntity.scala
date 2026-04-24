package net.metrosystems.ufm.stockassignment.entity
import net.metrosystems.base.persistence.Persistable
import java.util.Date

@serializable    
case class StockAssignArtDcStEntity (
		var orderDay: Date, 
    var deliveryDay: Date, 
    var sortGroup: Short, 
    var articleNo: Int,
    var varNo: Int,
    var bundleNo: Int,
    var subSysNo: Int,  
    var actualQty: Float,
    var wishQty:Float,
    
    var moq: Float,
    var orderFactor: Byte,
    var dcSuppNo: Int,
    var storeNo: Int) {
}


