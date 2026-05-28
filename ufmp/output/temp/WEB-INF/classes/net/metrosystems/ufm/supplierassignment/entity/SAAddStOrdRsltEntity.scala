package net.metrosystems.ufm.supplierassignment.entity

import net.metrosystems.base.util.StateChange
import java.util.Date

@serializable
case class SAAddStOrdRsltEntity(var stOrdNo:Long,
								var delDate:Date,
								var supName:String,
								var ordQty:Float = 0,
								var goodsRec:Float = 0,
								var distQty:Float = 0,
								var remQty:Float = 0,
								var selected:Boolean = false) extends StateChange{
	var projecktArtId = 0
	var dcNo = 0
	var tid_lief = 0l
	var lockBy:String = null
  var ordArtStatus = ""
}