package net.metrosystems.ufm.generalparameter.entity

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType

@serializable
case class DeliveryDayDCSupEntity(
     var _ordDcNumber: Option[Long]
  , var _ordDcName: Option[String] 
    ,var _delDayDcNum:Option[Long]
   ,var _delDayDcName:Option[String]
   ,var _comSuppNum:Option[Long]
   ,var _comSuppName:Option[String])extends StateChange {
  
  val DC_NAME_MAX_LENGTH = 255
  val DC_NUMBER_MAX_LENGTH = 19
  
  def ordDcNumber: Long = _ordDcNumber match {
    case None => 0
    case Some(s) => s
  }
  def ordDcNumber_(newOrdDCNumber: Long) = {
    _ordDcNumber = Option(newOrdDCNumber)
  } 
  
  def ordDcName: String = _ordDcName match {
    case None => ""
    case Some(null) => ""
    case Some(s) => s
  }
  def ordDcName_(newOrdDCName: String) = {
    _ordDcName = Option(newOrdDCName)
  }
  
 
   def delDayDcNum: Long = _delDayDcNum match {
    case None => 0
    case Some(s) => s
  }
  def delDayDcNum_(newOrdDelDCNumber: Long) = {
    _delDayDcNum = Option(newOrdDelDCNumber)
  } 
  
  def delDayDcName: String = _delDayDcName match {
    case None => ""
    case Some(null) => ""
    case Some(s) => s
  }
  def delDayDcName_(newOrdDelDCName: String) = {
    _delDayDcName = Option(newOrdDelDCName)
  }
  
  def comSuppNum: Long = _comSuppNum match {
    case None => 0
    case Some(s) => s
  }
  def comSuppNum_(newDCComSuppNumber: Long) = {
    _comSuppNum = Option(newDCComSuppNumber)
  } 
  
  def comSuppName: String = _comSuppName match {
    case None => ""
    case Some(null) => ""
    case Some(s) => s
  }
  def comSuppName_(newDCComSuppName: String) = {
    _comSuppName = Option(newDCComSuppName)
  }
  
 /* def delDayDcNum = {
    if(_delDayDcNum != None)  _delDayDcNum.get
    else 0
  } 
  def delDayDcNum_=(i: Int): Unit = {    
    _delDayDcNum = Some(i)
  }
 def delDayDcName = {
    _ordDcName match {
      case None => ""
      case Some(null) => ""
      case Some(_) => _delDayDcName.get
    }    
  }
  def delDayDcName_=(s: String): Unit = {   
    _delDayDcName = Some(s)
  } 
  
  
  
  def comSuppNum = {
    if(_comSuppNum != None)  _comSuppNum.get
    else 0
  } 
  def comSuppNum_=(i: Int): Unit = {    
    _comSuppNum = Some(i)
  }
   def comSuppName = {
    _ordDcName match {
      case None => ""
      case Some(null) => ""
      case Some(_) => _comSuppName.get
    }    
  }     
  def comSuppName_=(s: String): Unit = {   
    _comSuppName = Some(s)
  }  */
  
}