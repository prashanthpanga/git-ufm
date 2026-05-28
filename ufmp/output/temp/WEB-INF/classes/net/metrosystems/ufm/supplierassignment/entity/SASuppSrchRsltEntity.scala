package net.metrosystems.ufm.supplierassignment.entity

import net.metrosystems.base.util.StateChange

@serializable
case class SASuppSrchRsltEntity(var supNo:Int,
								 var supName:String,
								 var selected: Boolean = false) extends StateChange{
	var artNo:Long = 0
	var artVar = 0
	var buyingPrice = 0.0
}