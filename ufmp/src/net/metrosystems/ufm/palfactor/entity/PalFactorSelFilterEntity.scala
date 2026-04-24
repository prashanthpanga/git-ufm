package net.metrosystems.ufm.palfactor.entity

import java.util.Date

@serializable
case class PalFactorSelFilterEntity (var puar: Int,
  var assortment: String,
  var artNos: String,
  var variant: String,
  var bundle: String,
  var supNos: String,
  var blockingCode: String) {

}