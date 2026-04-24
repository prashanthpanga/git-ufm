package net.metrosystems.ufm.userroleaccess.entity

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import java.lang.{ Boolean => JBoolean }
import scala.collection.mutable.ListBuffer

case class UserRoleAccessEntity(screenName: String = "SA",
                           var _isAccesible: JBoolean,
                           var puarList: List[PuarHeadEntity],
                           seqNo: Int = 200) extends StateChange {
  var isChecked = false
  /** To set the required change type */
  override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state
  } //end of setChangeType  
  def isAccesible = _isAccesible
  def isAccesible_=(b: JBoolean): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _isAccesible = b
  }
}

case class PuarHeadEntity(puar: String, var isSelected: Boolean = false)
