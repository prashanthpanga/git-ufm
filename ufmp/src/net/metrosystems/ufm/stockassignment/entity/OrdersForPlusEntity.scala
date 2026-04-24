package net.metrosystems.ufm.stockassignment.entity
import net.metrosystems.base.persistence.Persistable
import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable    
case class OrdersForPlusEntity (
    var avg: ArtVarGeb,
    var dcSuppNo: Int,
    var orderNr: Int) {
}


