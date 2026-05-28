package net.metrosystems.ufm.preordering.entity

import net.metrosystems.base.util.StateChange
import java.util.Date

case class PreOrderArticlePublishEntity(
    
var preOrd_dd_Id:Long,
var preOrd_avg_Id:Long,
var salesDay:Date,
var storeDelDay:Date,
var dcDelday:Date=null,
var supNo:Int=0,
var dcNo:Int=0
) {
  

}

