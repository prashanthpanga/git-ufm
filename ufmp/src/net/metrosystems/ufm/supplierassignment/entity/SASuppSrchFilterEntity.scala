package net.metrosystems.ufm.supplierassignment.entity

import net.metrosystems.base.util.StateChange

@serializable
case class SASuppSrchFilterEntity(var supNo:String,
								 var supName:String) extends StateChange {

}