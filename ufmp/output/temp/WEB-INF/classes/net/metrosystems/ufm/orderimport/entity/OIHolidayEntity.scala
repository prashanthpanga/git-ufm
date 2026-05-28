package net.metrosystems.ufm.orderimport.entity

import java.util.Date

case class  OIHolidayEntity(
    var sId:Int,
    var stDelday:Date,
    var recalculatedStDelday:Date,
    var dcNo:Int,
    var dcDelday:Date,
    var recalculatedDCDelday:Date,
    var supNo:Int
     
    ) {
  
  var selected=""
  
  var sids:String=""
  
  var flag4DC=false
  
  var flag4DcCal=false
  
  var _isSelect: String = "1"
  
  var processType = 0
  
  var headSel = false
  
  var _oscalDelDay:Date = new Date
  
  def oscalDelDay=_oscalDelDay
  def  oscalDelDay_=(date:Date):Unit={
    _oscalDelDay=date
  }
  
  var _isDCSelect:String ="1"
  var notchangedDeldate:Date=new Date
  var projId:Long=0L

  
   def isSelect = _isSelect
  def isSelect_=(name: String): Unit = {      
    _isSelect = name
  }
  
  def isDCSelect = _isDCSelect
  def isDCSelect_=(name: String): Unit = {      
    _isDCSelect = name
  }
  
  
}
