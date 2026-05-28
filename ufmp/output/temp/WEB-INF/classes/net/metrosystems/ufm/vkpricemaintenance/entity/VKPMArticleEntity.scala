package net.metrosystems.ufm.vkpricemaintenance.entity

import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.{ StateChange, StateChangeType }
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import java.util.Date
import org.apache.wicket.Component
import org.apache.wicket.markup.html.WebMarkupContainer
case class VKPMArticleEntity(artNr: Int,
                             varNr: Int,
                             gebiNr: Int,
                             vkGebiNr: Int,
                             ProjId: Long,
                              var _validTill:java.util.Date =DateUtil.infiniteUtilDate
                             ) extends StateChange {
  var artDesc: String = ""
  var varDesc: String = ""
  var logCost: Float = 0f
  var weightedRatio: Float = 0f
  var avnnek: Float = 0f
  var nnbp: Float = 0f
  var _margin: Float = 0f
  var todayNSP: Float = 0f
  var currNSP: Float = 0f
  var _nsp: Float = 0f
 // var metroNr: Int = _
  val avg = ArtVarGeb(artNr, varNr, gebiNr)
  var subSysNr: Int = _
  var gebi: Int = _
  var avbp: Float = 0f
  var isCheck: Boolean = false
  var merchGrp: String = ""    // from in memoryh data
  var sgNo: Int = 0

  var dcList: ListBuffer[VKPMDCEntity] = ListBuffer[VKPMDCEntity]()
      
  private  var _pt = ""    // MA_GEBI_LOG_DAT.UC4_VERP_ART  (pacakging type  box ,net ,carten etc ) 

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
  
    var _artlevelNsp:Component =null
     def artlevelNsp = _artlevelNsp
  def artlevelNsp_=(value: Component): Unit = {   
    _artlevelNsp = value
  }
       
    var _artlevelMarginnr:Component =null
    def artlevelMarginnr = _artlevelMarginnr
  def artlevelMarginnr_=(value: Component): Unit = {   
    _artlevelMarginnr = value
  }
   
       var _artlevelValidtill:WebMarkupContainer =null
    def artlevelValidtill = _artlevelValidtill
  def artlevelValidtill_=(value: WebMarkupContainer): Unit = {   
    _artlevelValidtill = value
  }
     
  def validTill = _validTill 
  def validTill_=(s: Date): Unit = {
       if(artDesc!="")
    setChangeType(StateChangeType.UPDATE)
    _validTill = s
  }

  def artWeightRatio = dcList.foldLeft(0.0f)(_ + _.weightedRatio) / dcList.size
  
  
   /* avnnek = avbp * weightedratio + logcost 
     * avnnek value calculated at database level there just multiplying avbp * weightedraio
     * here we are adding logcost*/
  def artAvNNEK = (dcList.foldLeft(0.0f)(_ + _.avnnek) / dcList.size)+(logCost)
  
  def getMargin = {(nnbp == 0) match {
    case true =>  _margin = 0
    case _ => _margin = ((nsp - nnbp) * 100) / nnbp; margin
  }  }
  def getNSP = { _nsp = ((margin * nnbp) / 100) + nnbp; nsp }

  def getNNBP = {
    avbp = (dcList.foldLeft(0.0f)(_ + _.avbp) / dcList.size)
    logCost = (dcList.foldLeft(0.0f)(_ + _.logCost) / dcList.size)
    avnnek = dcList.foldLeft(0.0f)(_ + _.avnnek) / dcList.size
    nnbp = avnnek + logCost
  }

  def evaluteArtEntity(isNNBPCalReq: Boolean = false,isMargenCalReq:Boolean= false) = {   
    dcList.map(_.evaluteDCEntity(isNNBPCalReq,isMargenCalReq))
    todayNSP = (dcList.foldLeft(0.0f)(_ + _.todayNSP) / dcList.size)
    currNSP = (dcList.foldLeft(0.0f)(_ + _.currNSP) / dcList.size)
    _nsp = (dcList.foldLeft(0.0f)(_ + _.nsp) / dcList.size)
    if (isNNBPCalReq) getNNBP
    if (isMargenCalReq) getMargin
  }
  
   /** To get/set the required Package Type  */
  def pt = _pt
  def pt_=(value: String): Unit = {   
    _pt = value
  }
  
  def isAllExported = !(dcList.flatMap(_.storeList).filter(ele => (ele.status == null || ele.status==RootAppConstants.NEW || ele.status==RootAppConstants.STATUS_EPR || ele.status == RootAppConstants.STATUS_ERR)).size >0)

}



