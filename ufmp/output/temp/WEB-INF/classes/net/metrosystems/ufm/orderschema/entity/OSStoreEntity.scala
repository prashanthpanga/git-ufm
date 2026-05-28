package net.metrosystems.ufm.orderschema.entity

import java.lang.{Boolean => JBoolean}

import scala.annotation.serializable

import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.util.LeadTimes
import net.metrosystems.ufm.common.util.OrderDays

@serializable
case class OSStoreEntity(var _isSelected: JBoolean, var bkz_assign_id: Int, var bkz_group_id: Option[Int] = None, 
    var bkz: Option[Int], var bkz_desc: String, var hier_lfd: Option[Int]) extends Persistable[OSStoreEntity]
  with OrderDays
  with LeadTimes
  with StateChange {

  val tablename = ""

  /** To set the required change type */
  override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state
  } //end of setChangeType  

  def isSelected = _isSelected
  def isSelected_=(b: JBoolean): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _isSelected = b
  }

  var _LT1: Option[Int] = None
  def LT1 = _LT1
  def LT1_=(i: Option[Int]): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _LT1 = i
  }

  var _LT2: Option[Int] = None
  def LT2 = _LT2
  def LT2_=(i: Option[Int]): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _LT2 = i
  }

  var _schedId: Int = 0
  def schedId = _schedId
  def schedId_=(i: Int): Unit = {
    _schedId = i
  }

  def toCSV(indent: Int): String = {
    var s = ""
    for (i <- 0 until indent) s += ";"
    s += bkz_assign_id + ";"
    bkz match {
      case Some(i: Int) => s += i.toString
      case _ => ""
    }
    s += ";" + bkz_desc + ";"
    hier_lfd match {
      case Some(i: Int) => s += i.toString
      case _ => ""
    }
    s += ";"
    LT1 match {
      case Some(i: Int) => s += i.toString
      case _ => ""
    }
    s += ";"
    LT2 match {
      case Some(i: Int) => s += i.toString
      case _ => ""
    }
    s
  }
  
  var _foundLT14OPL: Option[Int] = None
  def foundLT14OPL = _foundLT14OPL
  def foundLT14OPL_=(l:  Option[Int]): Unit = {
    _foundLT14OPL = l
    LT1 = l
  }
  
  def getScheduleInfo() = {
    var result = new StringBuffer()
    result.append("BKZ:" + bkz.getOrElse("") + " LT1:" + LT1.getOrElse(""))
    result.append(" Mo["+getChebox(bestelltag_Mo)+"]"+lieferzeit1_Mo.getOrElse("") + " ")
    result.append("Di["+getChebox(bestelltag_Di)+"]"+lieferzeit1_Di.getOrElse("") + " ")
    result.append("Mi["+getChebox(bestelltag_Mi)+"]"+lieferzeit1_Mi.getOrElse("") + " ")
    result.append("Do["+getChebox(bestelltag_Do)+"]"+lieferzeit1_Do.getOrElse("") + " ")
    result.append("Fr["+getChebox(bestelltag_Fr)+"]"+lieferzeit1_Fr.getOrElse("") + " ")
    result.append("Sa["+getChebox(bestelltag_Sa)+"]"+lieferzeit1_Sa.getOrElse("") + " ")
    result.append("So["+getChebox(bestelltag_So)+"]"+lieferzeit1_So.getOrElse("") + " ")
    result.append("LT2:" + LT2.getOrElse(""))
    result.append(" Mo["+getChebox(bestelltag_Mo)+"]"+lieferzeit2_Mo.getOrElse("") + " ")
    result.append("Di["+getChebox(bestelltag_Di)+"]"+lieferzeit2_Di.getOrElse("") + " ")
    result.append("Mi["+getChebox(bestelltag_Mi)+"]"+lieferzeit2_Mi.getOrElse("") + " ")
    result.append("Do["+getChebox(bestelltag_Do)+"]"+lieferzeit2_Do.getOrElse("") + " ")
    result.append("Fr["+getChebox(bestelltag_Fr)+"]"+lieferzeit2_Fr.getOrElse("") + " ")
    result.append("Sa["+getChebox(bestelltag_Sa)+"]"+lieferzeit2_Sa.getOrElse("") + " ")
    result.append("So["+getChebox(bestelltag_So)+"]"+lieferzeit2_So.getOrElse("") + " ")
    
    
    result
  }
  
  private def getChebox(flag: Boolean) = if(flag) "X" else " "

 
}