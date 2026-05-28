package net.metrosystems.ufm.common.util.articlesearch.entity

import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.calc.ArtVarGeb

/**
 * A result article entity for a given search criteria.
 */
@serializable
case class ArtResultEntity (          var sg_no: Int
                                    , var art_no: Int
									, var art_bez: String
									, var sorten_text: String
									, var size_text:String
									, var varnr: Int
									, var gebi_nr: Int
									, var subSysNo:Int    = 0
									, var projArtId:Int   = 0
									, var bubp:BigDecimal = 0
									, var selected: Boolean = false
									, var tid: Long = -1
									)	extends StateChange {
  var ordNo:Int = 0
  //var size_text:String = _
  var palFact = ""
  var _cbb:Int  = 0
 // var promo:String = ""
    
  var artDCBlockingCode = false  
  def avg = new ArtVarGeb(art_no, varnr, gebi_nr) 
  
  def getTidProjArtId= (tid + ":" + projArtId)
  val disSgNo = sg_no match { case 0 => "";   case _ => sg_no + ""}
  
  def cbb = _cbb
  
  def cbb_=(value: Int): Unit = {
    _cbb = value
  }
}