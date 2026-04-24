package net.metrosystems.base.web.welcome.entity

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants
import java.util.Date

case class RecieveMessageEntity(
    var id:Int,
      var colorCheck:Int,
  var from:String="",
  var headLine:String="",
  var message:String="",
  createdDate:Date
) extends StateChange{
 
 
  override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state
  }
  def getSignalCodeForQuantityGap: Byte = colorCheck.toString match {
    case "1" => 1
    case "3" => 2
    case "2" => 8
    case _   => 1
  }
  
 
 
}
 case class PrioImage(var img:Int,var imgPath:String)
 
 case class UserPreferedData(
     puarList:List[Int]=List(),
     storesList:List[Int]=List(),
     userRole:Int = 0, // 1 - ADMIN, 2 - CM/CB, 3 - STORE/STORE2, 0 - others
     userId:String){
   val fromUser = userRole match {
     case RootAppConstants.ADMIN_USER => "Admin"
     case RootAppConstants.ONLY_CB_USER => "Buyer"
     case RootAppConstants.ONLY_STORE_USER => "Store"
     case _ => "OTHER"
   }
 }