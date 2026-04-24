package net.metrosystems.ufm.preorderingDistribution.entity

import net.metrosystems.ufm.common.util.UFMUtils
import org.apache.wicket._
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.mutable.ListBuffer
import java.sql.Connection
@serializable
case class PreOrderStoreInfo( var preordDeldayID:Int,var preOrderStoreId:Int,var hier_lfd:Int,
    var _storeQty:Float,
    
    var dc:Int,
    var editable:Boolean=true) {
  var storeID=0
  
 var stateChange:Boolean= false
 var suppsList = ListBuffer[PreOrderSupplierInfo]()
 var tid_lief:Long = -1
 var suppDcMarkUpContainer:WebMarkupContainer =null
 var totalQtywithStoresMarkUpContainer:WebMarkupContainer =null
 var suppDcTotalQtyMarkUpContainer:WebMarkupContainer =null
 var suppMoq:Float=0f
 var suppOrderFactor:Boolean=false
 var storeEditable:Boolean = true

 
 
     /** To get/set the required ordQty1  */
  def storeQty = UFMUtils.RoundFloat(_storeQty, 2)
  def storeQty_=(value: Float): Unit = {
      _storeQty = value
  }
  
  

     
}
  
  