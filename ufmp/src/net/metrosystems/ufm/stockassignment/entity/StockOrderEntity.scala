package net.metrosystems.ufm.stockassignment.entity
import java.util.Date
import scala.collection.mutable.HashMap
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.DateUtil
import java.text.SimpleDateFormat

@serializable
case class StockOrderEntity (
                             var avg: ArtVarGeb,
                             var dcNr: Int,
                             var vlHLfd: Int,
                             var vorbestArtId: Int,
                             var tid: Int,
		                     var ordNo: Int,
		                     var delDate: Date,
		                     var suppNo: Int,
		                     var ordQty: Float,
		                     var phyQty: Float,
		                     var distQty: Float,
		                     var nnbp:Float,
		                     var ordArtId:Int,
		                     var isSelected: Boolean = false		                    
		                     ) extends StateChange {
   //IM22102762  changes
   val df = new SimpleDateFormat("dd.MM.yyyy")
   var ordDate: Date =df.parse(df.format(new Date()))
   
   var _giQty  : Float = 0f
   
  def giQty =  _giQty
  def giQty_=(f: Float): Unit = {    
    _giQty = f
  }
	
  //var ordDate: Date = DateUtil.today  IM22102762  changes
//	"""
//
//sasdEnty.tid, sasdEnty.orderNo, sasdEnty.deliveryDay,
//      			 							                     sasdEnty.suppNo, sasdEnty.orderQuantity, sasdEnty.physicalStock, sasdEnty.assignedStock, true
//"""
	
	
	/** To set the required change type */
	override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state		
  }//end of setChangeType
		
	/* To get rem stock of an order */
	def remStock(): Float = {
		var remQty = 0f
    phyQty.isNaN() match {
      case true => {
        remQty = (ordQty - distQty)
      }
      case _ => {
      	remQty = (phyQty - distQty)                
      }
    }//end of null check
		
		remQty
	} 	
}

@serializable
case class SplitEntity (
      var storeId : Int
    , var dist1 : Float //AKT_MENGE_1
    , var dist2 : Float //AKT_MENGE_2
    , var dist3 : Float //AKT_MENGE_3
    , var dist4 : Float //AKT_MENGE_4
    , var tid     : Int //To identify the record
    , var tid_lief: Int //To identify the record   
) extends StateChange {
	def isQtyAssigned: Boolean = (this.dist1 > 0f || this.dist2 > 0f || this.dist3 > 0f || this.dist4 > 0f)
}

//
//object OrderSatatus extends Enumeration {	
//	val NONE     = Value("NONE")
//	val ADD      = Value("ADD")
//	val EXISTING = Value("EXISTING")
//	val REMOVED  = Value("REMOVED")
//}



