package net.metrosystems.ufm.ordermaintenance.entity

import net.metrosystems.base.util.StateChange

@serializable
case class SuppResultEntity(var supNo:Int,
							var supName:String,
							var selected: Boolean = false) extends StateChange{

}