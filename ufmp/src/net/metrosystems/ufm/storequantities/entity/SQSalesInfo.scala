package net.metrosystems.ufm.storequantities.entity

import net.metrosystems.ufm.common.calc.ArtVarGeb
@serializable
case class SQSalesInfoEntity(
        var artNr: Int,
        var varNr: Int,
        var gebiNr: Int,
        var sgNr: Int,
        var salesType: String,
        var salesTypeNumber: Int) {

  var sale_1: Float = 0.0f
  var sale_2: Float = 0.0f
  var sale_3: Float = 0.0f
  var sale_4: Float = 0.0f
  var sale_5: Float = 0.0f
  var sale_6: Float = 0.0f
  var sale_7: Float = 0.0f
  var sale_8: Float = 0.0f
  var sale_9: Float = 0.0f
  var sale_10: Float = 0.0f
  var sale_11: Float = 0.0f
  var sale_12: Float = 0.0f
  var sale_13: Float = 0.0f
  var sale_14: Float = 0.0f
  var sale_15: Float = 0.0f
  var stock: Float = 0.0f
  var DMS: Float = 0.0f
  var sales: Float = 0.0f
  val avg = ArtVarGeb(artNr, varNr, gebiNr)
  var artDesc: String = ""
  var varDesc: String = ""
  var subSysNr = 0
  
  def sales7DaysTot = sale_1+sale_2+sale_3+sale_4+sale_5+sale_6+sale_7
  def sales15DaysTot = sale_1+sale_2+sale_3+sale_4+sale_5+sale_6+sale_7+sale_8+sale_9+sale_10+sale_11+sale_12+sale_13+sale_14+sale_15

}