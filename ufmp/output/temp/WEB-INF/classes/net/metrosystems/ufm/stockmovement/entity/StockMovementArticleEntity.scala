package net.metrosystems.ufm.stockmovement.entity

import net.metrosystems.base.util.StateChange
import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootAppConstants

@serializable
case class StockMovementArticleEntity(var sgNr:Int 
                                       , var artNr: Int
                                       , var varNr: Int
                                       , var gebiNr: Int
                                      , var subSysNo:Int      = 0
                                      , var projArtId:Int
                                      , var orderType:String 
                                      , var ordNo:Int
                                      , var  ordDay: Date
                                      , var delDay: Date
                                      , var phyQty: Option[Float]
                                      , var ordQty: Float
                                      , var distQty: Float
                                      , var price: BigDecimal = 0.0
                                      , var suppNo:Int
                                      , var dcNo:Int
                                      , var distTid:Long
                                      , var ordTid:Long
                                      , var stWishQty: Float
                                      , var stDistQty:Float ) extends StateChange {
  /* Prepare the avg object */
  def avg = new ArtVarGeb(artNr, varNr, gebiNr)
  var cbb = 0
  var id = 0l

  var artDesc = ""
  var promo = ""
  var sortText = ""
  var sizeText = ""
  var availQty = 0f
  var distUpdStatus = ""
  var projectId: Long = 0

  var distOrdStatus: String = ""
  var suppName: String = ""
  var articleStatus: String = ""
  var hier_lfd = 0
  var sid = 0
  var storeName = ""
  var stOrdNr = 0l
  var mdlsExpStatus = ""
  var storeExpStatus = ""
  var wa_menge:String = null
  var wa_box:String = null
  var we_menge:String = null
  var we_box:String = null
  var transQty:Option[Float] = None
  var transBox:Option[Float] = None
  var transTime:String = null
  var mmsBubp: BigDecimal = 0.0
  
  var storeEntityList = ListBuffer[StockMovementArticleEntity]()
  

   /* To get rem stock of an article */
  def remQty: Float = {
    var remQty = 0f
    phyQty match {
      case Some(x) => remQty = (phyQty.get - (distQty ))
      case _       => remQty = (ordQty     - (distQty ))
    } //end of null check
    remQty
  }
  
  def getGIQty:Float={
    val giQty = storeEntityList.filter(ele => ele.orderType == RootAppConstants.MDLS_WA_TYP && ele.wa_menge != null).foldLeft(0f)(_ + _.wa_menge.toFloat)
    giQty
  }
  
  def getGIBoxQty:Float={
   storeEntityList.filter(ele => ele.orderType == RootAppConstants.MDLS_WA_TYP && ele.wa_box != null).foldLeft(0f)(_ + _.wa_box.toFloat)
  }
  
}