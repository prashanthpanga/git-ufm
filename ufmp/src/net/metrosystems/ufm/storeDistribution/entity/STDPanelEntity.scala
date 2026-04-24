package net.metrosystems.ufm.storeDistribution.entity

import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import scala.collection.JavaConverters._
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.util.UFMUtils
case class STDPanelEntity(var storeid: Int,   
                          var store_desc: String, 
                           var hier_lfd: Int, 
                           var share: Float=1,
                           id:Int,
                           var percentage:Float= 0f
                           ) {
  

}
case class STDPanelEntityP (var puar : Int,
                          var StoreInfoEntity:STDPanelEntity)  extends StateChange  {
  //def percentage = UFMUtils.RoundFloat(StoreInfoEntity.percentage, 2) 

}