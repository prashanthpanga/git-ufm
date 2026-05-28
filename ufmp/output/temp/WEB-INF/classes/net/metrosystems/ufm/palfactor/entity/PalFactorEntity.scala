package net.metrosystems.ufm.palfactor.entity

import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.annotation.serializable
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType

@serializable
case class PalFactorEntity(var artNr: String,
  var artDesc: String,
  var varNr: String,
  var gebiNr: String,
  var sgNr: String,
  var sorten_text: String,
  var sizeText: String,
  var assortment: String,
  var suppNo: String,
  var suppName: String,
  var subSys: Int) extends StateChange {

  var isUFMValue: Boolean = false
  var cbb = 0
  var _palFactor: String = ""

  def avg = new ArtVarGeb(artNr.toInt, varNr.toInt, gebiNr.toInt)
  val NUMBER_MAX_LENGTH = 19

  def palFactor = _palFactor
  def palFactor_=(newPalFactor: String) = {
    val intNewPalFactor = toInt(newPalFactor)
    if (((_palFactor == 0 && isUFMValue) || !isUFMValue) && intNewPalFactor != 0 && getChangeType == StateChangeType.NONE)
      setChangeType(StateChangeType.ADD)
    if (getChangeType != StateChangeType.ADD)
      setChangeType(StateChangeType.UPDATE)
    if (_palFactor != 0 && intNewPalFactor == 0) {
      if (getChangeType == StateChangeType.ADD) {
        setChangeType(StateChangeType.NONE)
      } else {
        setChangeType(StateChangeType.DELETE)
      }
    }
    val change = getChangeType
    _palFactor = newPalFactor
  }
  def setPalFactor(palFact: String) = _palFactor = palFact
  
  def toInt(s: String): Int = {
    try {
      s.toInt
    } catch {
      case e: Exception => 0
    }
  }
}