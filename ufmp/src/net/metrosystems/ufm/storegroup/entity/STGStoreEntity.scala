package net.metrosystems.ufm.storegroup.entity

import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType

case class STGFlatEntity(puar: Int, projId: Int, hierLfd: Int, stgId: Int, StgName: String, stgDeatilsId: Int)
case class STGStoreEntity(var sid: Int, hierLfd: Int) extends StateChange {
  var _selectedSGId: Int = _
  var prevSelectedSGId: Int = _

  var stGroupList = ListBuffer[StoreGroupEntity]()
  def selectedSGId = _selectedSGId
  
  def selectedSGId_=(value:Int):Unit={
    this.changeType = StateChangeType.UPDATE
    _selectedSGId  = value
  }
  
}

case class StoreGroupEntity(groupId: Int, groupName: String, enabled: Boolean)extends StateChange {
  var isChecked = false
}