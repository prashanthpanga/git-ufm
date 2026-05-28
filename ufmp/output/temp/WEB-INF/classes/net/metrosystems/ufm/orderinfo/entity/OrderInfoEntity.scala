package net.metrosystems.ufm.orderinfo.entity

import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb

case class OrderInfoEntity(artNr: Int,
                           varNr: Int,
                           gebiNr: Int,
                           Subsys_nr: Int,
                           supplier: Int,
                           dc: String,
                           orderNr: Long,
                           orderDay: Date,
                           delDate: Date,
                           amout: Float,
                           sOrder: Long,
                           Hid: Long,
                           buc: String,
                           soOrderTyp: String,
                           poOrderTyp: String,
                           dcDelDate:Date,
                           giQty:Float,
                           poOrderDay:Date,
                           ordQty:Float) {
  def avg = new ArtVarGeb(artNr, varNr, gebiNr)
  var description = ""
   var varDescription = ""
  var storeId = 0
  def getDelDate(): Date = (delDate == null) match { case true => delDate; case false => delDate }
}
                          