package net.metrosystems.ufm.pricemaintenance.entity

import java.util.Date
import scala.annotation.serializable
import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable
case class PMEntity(  var artNr: Int,
						  var artDesc: String,
						  var varNr: Int,
						  var varDesc: String,
						  var gebiNr: Int,
						  var supNo: Int,
						  var supName: String,
						  var bubp: BigDecimal,
						  var validFrom: Date,
						  var validTo: Date
						  , var promotion : String = ""
						 )  {
  
	var sgNr  = ""
	var subSys = 0
	var sorten_text = ""
	var sizeText = ""
	var cbb = 0 
  
	def avg = new ArtVarGeb(artNr, varNr, gebiNr)

} //end of the PMEntity
