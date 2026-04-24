package net.metrosystems.ufm.ordermaintenance.entity

import java.util.Date
import net.metrosystems.base.util.DateUtil

case class OMDeldayValidationEntity (
    var delday:Date,
    var recalculatedDelday:Date,var dc:Int=0){
  
 var _isSelect: String = "2" 
 
  def isSelect = _isSelect
  def isSelect_=(name: String): Unit = {      
    _isSelect = name
  } 

}