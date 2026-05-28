package net.metrosystems.ufm.ordermaintenance.stocord.entity
import java.util.Date
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.calc.ArtVarGeb

/**
 * An entity which will be used to hold the data related to OM attributes,
 * Ex: This will be used to read the initial data of OM
 */
@serializable
case class OMSOFlatEntity (	 var ordNo: Int,
                             var ordType: String,  
                             var ordDay: Date,
                             var delDay: Date,
                             var suppNo: Int,
                             var suppName:String,
                             var dcNo: Int,
                             var projectId: Long,
                             var ord_tid: Int,
                             var art: Int,
                             var varient: Int,
							 var gebi: Int,
							 var subSys: Int,
							 var phyQty: Float,
							 var ordQty: Float,
							 var distQty: Float,
							 var price: Float,
							 var projArtId:Int,
							 var articleStatus:String,
							 var ordStatus:String,	
							 var orgOrdQty: Float,
							 var orgPrice: Float
							 
)extends StateChange {
  def avg = ArtVarGeb(art, varient, gebi)
  var oldDelDay: Date = null
  var vorbest_id = 0l
var wws_head_status:Int=0
var wws_child_status:Int=0
var newOrdNo:Int=0
}// end of OMFlatEntity