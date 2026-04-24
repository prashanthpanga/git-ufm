package net.metrosystems.ufm.storetourmaintenance.entity

import net.metrosystems.base.util.StateChange

case class STMStQtyEntity(var puar:Int,
                          var hier_lfd:Int,
                          subsys:Int,
                          id:Int,
                          Qty1:Float,
                          Qty2:Float,
                          Qty3:Float,
                          Qty4:Float,
                        var  finalResult:Float=0)extends StateChange {
  
}