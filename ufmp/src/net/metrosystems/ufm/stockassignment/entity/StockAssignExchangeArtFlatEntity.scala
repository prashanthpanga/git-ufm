package net.metrosystems.ufm.stockassignment.entity
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.StateChangeType

@serializable
case class StockAssignExchangeArtFlatEntity (	 var   art_no: Int
												, var varnr: Int
												, var gebi_nr: Int
												, var dcNr:Int
												, var stHiefLfd:Int
)  extends Persistable[StockAssignExchangeArtEntity] with StateChange {
  val tablename = ""
    
	/** To set the required change type */
	override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state }//end of setChangeType    
}