

package net.metrosystems.ufm.generalparameter.entity

import java.lang.{Boolean => JBoolean}

import scala.annotation.serializable

import net.metrosystems.base.util.StateChange

@serializable 
case class SuppWhitelistEntitty(
    var _puarNo: Option[String]
   , var _supplierNo: Option[Int]
  , var _supplierName: Option[String]     
  , var canEdit: JBoolean = false
  ) extends StateChange {
  
    private[this] var isNew: JBoolean = false
    
  
     def puarNo = {
    _puarNo match {
      case None => ""
      case Some(null) => ""
      case Some(_) => _puarNo.get
    }
  } 
  def puarNo_=(i: String): Unit = {    
    _puarNo = Some(i)
  }
    
  def supplierNo = {
    if(_supplierNo != None)  _supplierNo.get
    else 0
  } 
  def supplierNo_=(i: Int): Unit = {    
    _supplierNo = Some(i)
  }
  
  def supplierName = {
    _supplierName match {
      case None => ""
      case Some(null) => ""
      case Some(_) => _supplierName.get
    }    
  }
  def supplierName_=(s: String): Unit = {   
    _supplierName = Some(s)
  }
  
 
  /* To know whether the suppier is new paxd supplier or not */
  def setAsNew = { isNew = true }
  def isNewPaxdSupplier = isNew
}