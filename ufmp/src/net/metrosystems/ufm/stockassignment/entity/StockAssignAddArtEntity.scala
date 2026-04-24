package net.metrosystems.ufm.stockassignment.entity

import java.lang.{ Boolean => JBoolean }
object StockAssignAddArtEntity {
 
  def apply() = new StockAssignAddArtEntity(false,0,0,0,0,0,0,"","","","",0,0,"","")
}
import java.util.Date

@serializable
case class StockAssignAddArtEntity(
    var isSelected: JBoolean,
  var sortGroup: Int,
  var articleNumber: Int,
  var variantNumber: Int,
  var gebiNumber: Int,
  var bundle: Int,
  var subsys: Int,
  var description: String,
  var sortText: String,
  var fullsortText: String,
  var sizeText: String,
  var cbb: Int,
  var palFactor: Int,
  var info: String,
  var promotion: String) {
}

