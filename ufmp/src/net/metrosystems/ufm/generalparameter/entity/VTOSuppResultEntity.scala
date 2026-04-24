package net.metrosystems.ufm.generalparameter.entity

import net.metrosystems.base.util.StateChange

@serializable
case class VTOSuppResultEntity(var supNo:Int,
              var supName:String,
              var selected: Boolean = false) extends StateChange{

}