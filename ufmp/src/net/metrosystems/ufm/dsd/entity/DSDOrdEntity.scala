package net.metrosystems.ufm.dsd.entity

import scala.annotation.serializable

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable
case class DSDOrdEntity(  var artNr: Int,
						  var artDesc: String,
						  var varNr: Int,
						  var gebiNr: Int,
						  var subSys: Int,
						  var moq: Float,
						  var _price: BigDecimal,
						  var _ordQty: BigDecimal,
						  var projectArtId: Int = 0,
						  var ordNo: Long = 0,
						  var status: String = "",
						  var tid: Int = 0,
						  var factor: Boolean = false,
						  var storeStock: Float) extends StateChange {

  var marktBestellArtId:String = null  

  def avg = ArtVarGeb(artNr, varNr, gebiNr)
  def avgWithSalesBundle = ArtVarGeb(artNr, varNr, vkGebiNr)
  
  var sgNr = ""
  var sortText = ""
  var sizeText = ""
  var cbb  = 0
  var mrp:Float  =0
  var promotion = ""
  var vat:Float=0
  var EK_MWST:Int=0
  var vkGebiNr:Int = 0
  var hsn:String=null
  var cGST:Float=0
  var sGST:Float=0
  var iGST:Float=0
  var cess:Float=0
  var mmsBubp:Float = 0

  def ordQty = _ordQty
  def ordQty_=(f: BigDecimal): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _ordQty = f
  }

  def price = _price
  def price_=(f: BigDecimal): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _price = f
  }
  var bubp: BigDecimal = 0f
} //end of the DSDOrdEntity
