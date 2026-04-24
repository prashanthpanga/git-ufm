package net.metrosystems.ufm.vkpricemaintenance.entity

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity

case class VKPMStoreEntity(avg: ArtVarGeb,dcnr: Int, sid: Int, sname: String, hierlfd: Int, vkGebiNr: Int, avbp: Float = 0f, weightedRatio: Float = 0f, avnnek: Float = 0f,
var _storeValidTill:java.util.Date =DateUtil.infiniteUtilDate    ) extends StateChange {
  var logCost: Float = 0f
  var _margin: Float = 0f
  var todayNSP: Float = 0f
  var currNSP: Float = 0f
  var _nsp: Float = 0f
  var dcNr: Int = _
  var storeId = 0
  var status: String = ""

  def margin = UFMUtils.RoundFloat(_margin, 2) 
  def margin_=(value: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _margin = value
  }

  def nsp =UFMUtils.RoundFloat(_nsp, 2)
  def nsp_=(value: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _nsp = value
  }
  
 
     def storeValidTill = _storeValidTill 
  def storeValidTill_=(s: Date): Unit = {
    setChangeType(StateChangeType.UPDATE)
  
    _storeValidTill = s
  }


  def getMargin = {
    (nnbp == 0) match {
    case true =>  _margin = 0
    case _ => _margin = ((nsp - nnbp) * 100) / nnbp; margin
  } 
    }
  def getNSP = { _nsp = ((margin * nnbp) / 100) + nnbp; nsp }
  def nnbp = {
    avnnek + logCost
  }
}