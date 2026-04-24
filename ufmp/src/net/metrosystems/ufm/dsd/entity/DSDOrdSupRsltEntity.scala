package net.metrosystems.ufm.dsd.entity
import net.metrosystems.base.util.StateChange

@serializable
case class DSDOrdSupRsltEntity(var supNo:Int,
							var supName:String,
							var selected: Boolean = false) extends StateChange{

}