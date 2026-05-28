package net.metrosystems.ufm.StoreExclusion.entity


import scala.annotation.serializable
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import java.util.Date

@serializable
case class StoreFlatEntity(var id: Int,  var bkz: Option[Int], var bkz_desc: String, var hier_lfd: Option[Int], var isClosed: Boolean = false, var isClosedForStoreExport: Boolean = false, var ValidFrom: Date=null, var validTill: Date=null) extends StateChange {
 
//   override def setChangeType(state: StateChangeType.Value): Unit = {
//    changeType = state
//  } //end of setChangeType  
   
   
//    def isClosed = isClosed
//  def isClosed_=(b: Boolean): Unit = {
//    setChangeType(StateChangeType.UPDATE)
//    _isClosed = b
//  }
//    
    
}