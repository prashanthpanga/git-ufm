package net.metrosystems.ufm.preordering.entity

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.StateChangeType
import java.util.Date

case class PreOrderEntity(  
    var preOrderId:Long,
   var  curr_weak:Int,
   var _del_day_calc_type:String,
   var _store_sales_from:java.util.Date,
   var _store_sales_to:java.util.Date,
   var _store_capture_from:java.util.Date,
    var _store_capture_to:java.util.Date,
    var _cot:String ="",
    var _sales_desc:String,
    var status:String,
    var eksg_xd_id:Int , 
    var selected: Boolean = false
)  extends StateChange{
  
  var _fixedstoreDelDays:String=""
  var _fixedPlatformDeldays : String=""
  
  
  
  
    def fixedstoreDelDays = _fixedstoreDelDays 
  def fixedstoreDelDays_=(s: String): Unit = {
    setChangeType(StateChangeType.UPDATE)
    if(s == null) _fixedstoreDelDays = ""
    else _fixedstoreDelDays = s
  }
  
   def fixedPlatformDeldays = _fixedPlatformDeldays 
  def fixedPlatformDeldays_=(s: String): Unit = {
    setChangeType(StateChangeType.UPDATE)
    if(s == null) _fixedPlatformDeldays = ""
    else _fixedPlatformDeldays = s
  }
  
    def cot = _cot 
  def cot_=(s: String): Unit = {
    setChangeType(StateChangeType.UPDATE)
    if(s == null) _cot = ""
    else _cot = s
  }
    
    
      def sales_desc = _sales_desc 
  def sales_desc_=(s: String): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _sales_desc = s
  }
    
     def store_sales_from = _store_sales_from 
  def store_sales_from_=(s: Date): Unit = {
    setChangeType(StateChangeType.UPDATE)
  
    _store_sales_from = s
  }
    
      def store_sales_to = _store_sales_to 
  def store_sales_to_=(s: Date): Unit = {
    setChangeType(StateChangeType.UPDATE)
  
     _store_sales_to= s
  }
    
       def store_capure_from = _store_capture_from 
  def store_capture_from_=(s: Date): Unit = {
    setChangeType(StateChangeType.UPDATE)
  
    _store_capture_from = s
  }
    
        def store_capture_to = _store_capture_to 
  def store_capture_to_=(s: Date): Unit = {
    setChangeType(StateChangeType.UPDATE)
  
    _store_capture_to = s
  }
    
        
    
    def del_day_calc_type=_del_day_calc_type
    def del_day_calc_type_=(s: String): Unit = {
    setChangeType(StateChangeType.UPDATE)
    if(s == null) _del_day_calc_type = ""
    else _del_day_calc_type = s
  }

  var puar:Int=0
    var userID = ""
    var isSelectedRow = false
  var storeGroupID: Option[Int] = None
  var storeGroupName: String = ""
   var assortType:Int=0
  var saAssortExpStatus:Int=0
  
  
 def isEnable=(status==RootAppConstants.PREPARE)

}