package net.metrosystems.ufm.common.util

import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.StateChange

case class MRPBUBPVATGSTEntity(artNr: Int,
                               varNr: Int,
                               gebiNr: Int) extends StateChange {
  
  var vkGebiNr:Int = 0
 // var suppNo: Int
 // var dcHierlfd: Int
  var mrp:Float = 0
  var vat:Float = 0
  var EK_MWST:Int = 0
  var hsn:String = null
  var cGST:Float = 0
  var sGST:Float = 0
  var iGST:Float = 0
  var cess:Float = 0
  var price: BigDecimal = 0.0
  
  def avg = ArtVarGeb(artNr, varNr, gebiNr)
  def avgWithSalesBundle = ArtVarGeb(artNr, varNr, vkGebiNr)
 
  
}