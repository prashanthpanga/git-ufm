package net.metrosystems.ufm.vkpricemaintenance.entity

import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import java.util.Date
import org.apache.wicket.Component
import org.apache.wicket.markup.html.WebMarkupContainer

case class VKPMDCEntity(avg: ArtVarGeb,  vkGebiNr: Int,dcnr: Int, avbp: Float = 0f, weightedRatio: Float = 0f,  avnnek: Float = 0f,var _dcValidTill:java.util.Date =DateUtil.infiniteUtilDate) extends StateChange {

  var logCost: Float = 0f
  var nnbp: Float = 0f
  var _margin: Float = 0f
  var todayNSP: Float = 0f
  var currNSP: Float = 0f
  var _nsp: Float = 0f
  var dcId = 0
  
  var priceId=0
  var storeList: ListBuffer[VKPMStoreEntity] = ListBuffer[VKPMStoreEntity]()

  def margin = UFMUtils.RoundFloat(_margin, 2) 
  def margin_=(value: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _margin = value
  }
 def nsp = UFMUtils.RoundFloat(_nsp, 2) 
  def nsp_=(value: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _nsp = value
  }
 
     var _dclevelValidtill:WebMarkupContainer =null
    def dclevelValidtill = _dclevelValidtill
  def dclevelValidtill_=(value: WebMarkupContainer): Unit = {   
    _dclevelValidtill = value
  }
     def dcValidTill = _dcValidTill 
  def dcValidTill_=(s: Date): Unit = {
    setChangeType(StateChangeType.UPDATE)
  
    _dcValidTill = s
  }
     
     def dcValidTillInt_=(s: Date): Unit = {
    _dcValidTill = s
  }
     var _dclevelNsp:Component =null
     def dclevelNsp=_dclevelNsp
     def dclevelNsp_=(value:Component):Unit={
      _dclevelNsp=value
    }
    var _dclevelMarginnr:Component =null
      def dclevelMarginnr=_dclevelMarginnr
     def dclevelMarginnr_=(value:Component):Unit={
      _dclevelMarginnr=value
    }

  def evaluteDCEntity(isNNBPCalReq: Boolean = false,isMargenCalReq:Boolean= false) = {
    if (isNNBPCalReq) { storeList.foreach(_.getMargin); getNNBP }
    todayNSP = (storeList.foldLeft(0.0f)(_ + _.todayNSP) / storeList.size)
    currNSP = (storeList.foldLeft(0.0f)(_ + _.currNSP) / storeList.size)
    _nsp = (storeList.foldLeft(0.0f)(_ + _.nsp) / storeList.size)
    //margin = (storeList.foldLeft(0.0f)(_ + _.margin) / storeList.size)
    if (isMargenCalReq) getMargin
  }

  def getNNBP = {
    logCost = (storeList.foldLeft(0.0f)(_ + _.logCost) / storeList.size)
    nnbp = avnnek + logCost
  }
  def getMargin = { (nnbp == 0) match {
    case true =>  _margin = 0
    case _ => _margin = ((nsp - nnbp) * 100) / nnbp; margin
  }  }
  def getNSP = { _nsp = ((margin * nnbp) / 100) + nnbp; nsp }
}