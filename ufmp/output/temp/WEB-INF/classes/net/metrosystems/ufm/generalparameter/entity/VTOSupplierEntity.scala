package net.metrosystems.ufm.generalparameter.entity

import java.lang.{Boolean => JBoolean}

import scala.annotation.serializable

import net.metrosystems.base.util.StateChange

@serializable 
case class VTOSupplierEntity(
    var _supplierNo: Option[Int]
  , var _supplierName: Option[String] 
    ,var _tradingOffice:Option[String]
   ,var _fileidentifier:Option[String]
  , var canEdit: JBoolean = false,
  var webserviceCheck: JBoolean = false) extends StateChange {
  
    private[this] var isNew: JBoolean = false
    
    
    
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
  
  def tradingOffice = {
    _tradingOffice match {
      case None => ""
      case Some(null) => ""
      case Some(_) => _tradingOffice.get
    }    
  }
  def tradingOffice_=(s: String): Unit = {   
    _tradingOffice = Some(s)
  }
  def fileidentifier = {
    _fileidentifier match {
      case None => ""
      case Some(null) => ""
      case Some(_) => _fileidentifier.get
    }    
  }
  def fileidentifier_=(s: String): Unit = {   
    _fileidentifier = Some(s)
  }
  /* To know whether the suppier is new paxd supplier or not */
  def setAsNew = { isNew = true }
  def isNewPaxdSupplier = isNew
}