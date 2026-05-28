package net.metrosystems.ufm.stockassignment.entity

import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable    
case class BBDArtEntity (
    var sgNr :Int,
    var artNr: Int,
    var varNr:Int,
    var gebiNr:Int,
    var dcNo: Int,
    var bbdQty: Float,
    var distQty: Float,
    var bbdDate: Date) {
  
  def avg = new ArtVarGeb(artNr, varNr, gebiNr) 
}