package net.metrosystems.ufm.projectarticle.entity

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import scala.annotation.serializable
import java.util.Date
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.ListBuffer

@serializable
case class ProjectArtEntity(
							  var sortNo: String,
							  var artNo: Int,
							  var varNo: Int,
							  var gebiNo: Int,
							  var artDesc: String,
							  var artSort: String,
							  var artSize: String,
							  var info: String,
							  var bcCurrent: Int = -1, //current value of the BC update 
							  var promotion: String,
							  var proArtSl: Long,
							  var proArtId: Long,
							  var validFrom: Date,
							  var validTo: Date,
							  var proSl: Long,
							  var selected: Boolean = false) extends StateChange {
  
  def avg = ArtVarGeb(artNo, varNo, gebiNo)
  
  var subsysNo: Int = 0
  var cbb: Int = 0
  var isSelectedRow = false
  var isActiveSl = true
  var srNo = 0
  var isWriteMode = false  
  var bcSet: Boolean = false
  var isClosed: Boolean = false
  var old_status_isClosed = false 
  var old_status_ibcDate : Date =_
  var terminationState = 0
  var styleClass = RootAppConstants.STYLE_NONE
  var stockOrdList = ListBuffer[ProjectArtStockOrdEntity]()
  var targetProjId:Long = 0
  var targetProjVLId = 0l

} //end of the ProjectEntity

@serializable
case class ProjectArtStockOrdEntity(
						var artNr:Int,
						var varNr:Int,
						var gebiNr:Int,
						var subSysNr:Int,
						var oldOrdNr:Long,
						var ordStatus:String,
						var ordDate:Date,
						var delDay:Date,
						var suppNr:Int,
						var dcNr:Int,
						var oldProjId:Long,
						var oldProjVlId:Long,
						var oldProjArtId:Long,
						var ordQty:Float,
						var phyQty:Float,
						var distQty:Float,
						var price:Float,
						var artStatus:String,
						var we_menge :Float,
						var we_box:Float,
            			var vorbest_id:Long
            
  ){
 
var newOrdNr = 0l
var isOrdRefExists = false
}

