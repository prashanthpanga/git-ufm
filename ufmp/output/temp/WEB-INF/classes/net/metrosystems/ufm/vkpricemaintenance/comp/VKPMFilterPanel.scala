package net.metrosystems.ufm.vkpricemaintenance.comp

import scala.collection.JavaConversions._
import collection.JavaConversions._
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ArrayBuffer }
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.{ AjaxFormValidatingBehavior, AjaxFormComponentUpdatingBehavior }
import org.apache.wicket.markup.html.form.{ Form, ListMultipleChoice, DropDownChoice }
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.component.link.{ MSAjaxLink, MSAjaxSubmitLink }
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.vkpricemaintenance.VKPMScreen
import net.metrosystems.ufm.vkpricemaintenance.entity.VKPMFilterEntity
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.storegroup.entity.STGGlue
import net.metrosystems.ufm.storegroup.entity.STGFilterEntity
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.util.MSCompSettings

class VKPMFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: VKPMScreen) extends MSFilterPanel(id, modal) {

  val puarList = ListBuffer[Int]()
  val dcDBList = new ListBuffer[String]()
  var sortDCDBList = new ListBuffer[String]()
  var islandStgNames = ListBuffer[String]()
  var selectedVals = ArrayBuffer[String]()
  val proNameList = ListBuffer[String]()

  val dcMD = RootApp.proxyMD.getDCInfoMap()

  dcMD.foreach(eleDC => {
    dcDBList.append(eleDC._2.dcNr.toString())
  })
  
  /*
   * Sorting the DC's list$anon$1
   */
  if (dcDBList.size > 0) sortDCDBList = dcDBList.sortWith((a, b) => a.compareTo(b) < 0)

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /** Prepare the PUAR List */
//  assrtdbList.map(a => puarList.append(a.puar))
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("mainmenu_sellingpricemaintenance").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = ms.screenPuarList.get("mainmenu_sellingpricemaintenance") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_sellingpricemaintenance").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  } 

  /**
   *  Get the assortment for the selected puar
   */
  def buildFreshAssortMap(fdList: List[AssortmentEntity]) = {
    proNameList.clear;proNameList.append("")
    fdList.map(ele => proNameList.append(ele.assrtName))
  } //end of buildFreshAssortMap

  //log.debug("assortment:" + assortment)

  val puar = inputParams.getValues("paramPUAR").head
  var stGrpName = inputParams.getValues("paramstoreGroups").head.toString()
  var paramDC = inputParams.get("paramDC").toString()
  var proName = inputParams.getValues("paramProName").head.toString()
  var projektID = inputParams.getValues("pid").head.toString()
  if (projektID == null || projektID.trim() == "") projektID = "0"
  
  val varSgNo = inputParams.get("paramSgNos").toString()
  val varArtNo = inputParams.get("paramartNos").toString()
  val varArtDesc = inputParams.get("paramartDesc").toString()

   val varVarNo = inputParams.get("paramVarNos").toString()
   
   var isAllArticles=if (!inputParams.get("paramisAllArticles").isNull()) inputParams.get("paramisAllArticles").toString() else "false"
  var dcTreeHide=if (!inputParams.get("paramisDcTreeHide").isNull()) inputParams.get("paramisDcTreeHide").toString() else "false"
  val listvalsAsString = inputParams.get("paramDcList").toString()
  
  val varMerGroupId = inputParams.get("paramMerGroupId").toString()
  
  if (listvalsAsString != null && listvalsAsString.length() > 0) {
    selectedVals.clear()
    listvalsAsString.split(",").foreach((s: String) => selectedVals.add(s.trim))
  } else {
    selectedVals.clear()
  }

  var vkpmEntity = VKPMFilterEntity(projektID.toInt, puar.toInt, proName, stGrpName, paramDC, selectedVals, varSgNo, varArtNo, varArtDesc,0,varVarNo,isAllArticles.toBoolean,varMerGroupId,dcTreeHide.toBoolean)
  val stgList = ListBuffer[(Int,Int,String)]()
  val stgNameIdMap = HashMap[String,Int]()
  val stgNameList = ListBuffer[String]()
  def getSTGInfo(){
    stgList.clear
    stgList.++=(new STGGlue(STGFilterEntity(0,vkpmEntity.puar,"","")).getAllGroupsinfo)
  }
  
  getSTGInfo
  loadSTGInfo
  def loadSTGInfo={
    stgNameIdMap.clear;stgList.filter(_._1 == vkpmEntity.projektID).map(ele=>stgNameIdMap.+=(ele._3 -> ele._2))
    stgNameList.clear;stgNameList.append("");stgNameIdMap.keySet.toList.sorted.map(stgNameList.append(_))
    
  }

  /**
   * Refreshing the assortment list based on the puar value.
   */
  val assortList = assrtdbList.filter(elePuar => elePuar.puar == puar.toInt)
  if (assortList.size > 0) buildFreshAssortMap(assortList)

  def getselProId() = {
    val selProOption = ms.assrtdbList.filter(elePro => elePro.assrtName.equalsIgnoreCase(vkpmEntity.assrtName)).headOption
    selProOption match { case Some(x) => selProOption.get.projektID case _ => 0 }
  }

  /**
   * Create Form component and all other components
   * to the form
   */

  val form = new Form("form")
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)

  val puarcmp = MSDropDownChoice("puarCombo", VarModel(vkpmEntity.puar, vkpmEntity.puar_=), puarList.distinct.toList, form)

  val assrtcmp = new DropDownChoice("assrt-name", VarModel(vkpmEntity.assrtName, vkpmEntity.assrtName_=), proNameList)
  assrtcmp.setOutputMarkupId(true)
  form add assrtcmp

  val storeGroups = new DropDownChoice("storeGroup", VarModel(vkpmEntity.storeGroupName, vkpmEntity.storeGroupName_=), stgNameList)
  storeGroups.setOutputMarkupId(true)
  form.add(storeGroups)

  /**
   * Setting the default value on load.
   */
  if (vkpmEntity.dcList.isEmpty) {
    val defaultValue = ArrayBuffer[String]()
    if (sortDCDBList.size > 0) {
      defaultValue.append(sortDCDBList.get(0))
      vkpmEntity.dcList_=(defaultValue)
    }
  }

  val dcList = new ListMultipleChoice[String]("dcList", VarModel.forList(vkpmEntity.dcList), sortDCDBList)
  dcList.setOutputMarkupId(true)
  dcList.setMaxRows(4)
  form.add(dcList)
  
  val sgNos = new MSRichGenTextField("sgnos", VarModel(vkpmEntity.sgNo, vkpmEntity.sgNo_=))
  sgNos.setOutputMarkupId(true)
  form.add(sgNos)
  
  val artNos = new MSRichGenTextField("artnos", VarModel(vkpmEntity.artNo, vkpmEntity.artNo_=))
  artNos.setOutputMarkupId(true)
  form.add(artNos)
  
  val varNos = new MSRichGenTextField("varnos", VarModel(vkpmEntity.varNo, vkpmEntity.varNo_=))
  varNos.setOutputMarkupId(true)
  form.add(varNos)
  
  val isAutoExportMSCSettings = (MSCompSettings(() => true, () => true))
  val isAutoExport = MSCheckBox("isAutoExport", VarModel(vkpmEntity.isAllArticles, vkpmEntity.isAllArticles_=), form)(isAutoExportMSCSettings)
//isDcTreeHide
val isDcTreeHideMSCSettings = (MSCompSettings(() => true, () => true))
  val isDcTreeHide = MSCheckBox("isDcTreeHide", VarModel(vkpmEntity.isDcTreeHide, vkpmEntity.isDcTreeHide_=), form)(isDcTreeHideMSCSettings)

  val artDesc = new MSRichGenTextField("artdesc", VarModel(vkpmEntity.artDesc, vkpmEntity.artDesc_=))
  artDesc.setOutputMarkupId(true)
  form.add(artDesc)

  val merchGrp = new MSRichGenTextField("merchGrp", VarModel(vkpmEntity.merchGrp, vkpmEntity.merchGrp_=))
  merchGrp.setOutputMarkupId(true)
  form.add(merchGrp)

  puarcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      val proList = ms.assrtdbList.filter(elePuar => elePuar.puar == vkpmEntity.puar)
      getSTGInfo
      buildFreshAssortMap(proList)
      if (!proNameList.isEmpty) vkpmEntity.assrtName_=(proNameList.head)
      vkpmEntity.projektID_=(getselProId)
      loadSTGInfo
      target.add(assrtcmp)
      target add storeGroups
    }
  })
  
  
  
  
   varNos.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      
     // vkpmEntity.varNo_=
      /*if (vkpmEntity.assrtName != "") vkpmEntity.projektID_=(getselProId) else vkpmEntity.projektID = 0
      loadSTGInfo
      target add storeGroups*/
    }
  })

  isAutoExport.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      /*if (vkpmEntity.assrtName != "") vkpmEntity.projektID_=(getselProId) else vkpmEntity.projektID = 0
      loadSTGInfo
      target add storeGroups*/
    }
  })
  
  isDcTreeHide.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      
    }
  })
  
  assrtcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (vkpmEntity.assrtName != "") vkpmEntity.projektID_=(getselProId) else vkpmEntity.projektID = 0
      loadSTGInfo
      target add storeGroups
    }
  })

  var isFromOK = false

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    /**
     *  if no Values are transfered, check if form processing was done
     * and have in Mind that F7/F8 use AJAX  (no form processing by default!)
     */
    (target: AjaxRequestTarget, form: Form[_]) => {
      val sbRes = ms.validate.isValidAdlFilterCriteria(vkpmEntity)
      if(sbRes==null){
      isFromOK = true
      onExecute(target)
      }else {
        ms.showErrorMsg(sbRes.toString(), target)}
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okSubmitLink)

  /** Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  form.add(lnk)

  /*
   * Start Form processing via Ajax ... . 
   * be sure that all FormComponents are already added to the form!!! 
   */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onkeyup");

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onchange");

  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
   val sbRes = ms.validate.isValidAdlFilterCriteria(vkpmEntity)
    if (isFromOK)
      doOnExecute(target)
     else {
       val sbRes = ms.validate.isValidAdlFilterCriteria(vkpmEntity)
       if(sbRes == null)doOnExecute(target)
       else {ms.showErrorMsg(sbRes.toString,target)}
     }

  } //end of onExecute

  def doOnExecute(target: AjaxRequestTarget) = {
    log.debug("...called doRespond")
    // if F8 shall be limited to execute only when modal is shown ...
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        vkpmEntity.projektID_=(getselProId)
        vkpmEntity.storeGroupId = stgNameIdMap.getOrElse(vkpmEntity.storeGroupName, 0)
        var submitParameters: PageParameters = new PageParameters
        if (vkpmEntity.dcList.size() > 0) {
          vkpmEntity.dcNr = vkpmEntity.dcList.mkString(",")
          submitParameters.set("paramDC", vkpmEntity.dcNr)
        } else submitParameters.set("paramDC", dcDBList.mkString(","))

        if (vkpmEntity.dcList.size() > 0) {
          submitParameters.set("paramDcList", vkpmEntity.dcList.mkString(","))
        } else submitParameters.set("paramDcList", "")
        submitParameters.set("paramPUAR", vkpmEntity.puar)
        submitParameters.set("pid", vkpmEntity.projektID.toString())
        submitParameters.set("paramProName", vkpmEntity.assrtName)
        submitParameters.set("paramstoreGroups", vkpmEntity.storeGroupName)
        submitParameters.set("paramstoreGroupId", vkpmEntity.storeGroupId)
		submitParameters.set("paramSgNos", if (vkpmEntity.sgNo == null) "" else vkpmEntity.sgNo)
        submitParameters.set("paramartNos", if (vkpmEntity.artNo == null) "" else vkpmEntity.artNo)
        submitParameters.set("paramartDesc", if (vkpmEntity.artDesc == null) "" else vkpmEntity.artDesc)
        submitParameters.set("paramVarNos", if (vkpmEntity.varNo == null) "" else vkpmEntity.varNo)
        submitParameters.set("paramMerGroupId", if (vkpmEntity.merchGrp == null) "" else vkpmEntity.merchGrp)
        submitParameters.set("paramisAllArticles", vkpmEntity.isAllArticles.toString())
        submitParameters.set("paramisDcTreeHide", vkpmEntity.isDcTreeHide.toString())
        var paramNaviMap = if (!inputParams.get("paramNaviMap").isNull()) inputParams.get("paramNaviMap").toString() else ""
        var isSA = if (!inputParams.get("isSAFilter").isNull()) inputParams.get("isSAFilter").toBoolean() else false
        if (paramNaviMap != null && !paramNaviMap.equals("")) {
          if (isSA) {
            submitParameters.set("isSAFilter", true)
            submitParameters.set("isFromFilter", false)
          } else {
            submitParameters.set("isSTASFilter", true)
            submitParameters.set("isFromFilter", false)
          }
          inputParams.remove("paramDC")
          inputParams.remove("paramDcList")
          inputParams.remove("paramPUAR")
          inputParams.remove("pid")
          inputParams.remove("paramProName")
          inputParams.remove("paramstoreGroups")
          inputParams.remove("paramstoreGroupId")
		  inputParams.remove("paramSgNos")
          inputParams.remove("paramartNos")
          inputParams.remove("paramartDesc")
          inputParams.remove("paramVarNos")
          inputParams.remove("paramMerGroupId")
          inputParams.remove("paramisAllArticles")
          inputParams.remove("paramisDcTreeHide")
        } else
          submitParameters.set("isFromFilter", true)
        log.info("submitparameter for VKprice : " + submitParameters)
        ms.yellowPanel.isModalEnabled = false
        target.add(ms.getYellowPanel.modalpanel)

        val url = urlFor(classOf[VKPMScreen], if (paramNaviMap != null && !paramNaviMap.equals("")) submitParameters.mergeWith(inputParams) else submitParameters)
        target.appendJavaScript("window.location='" + url + "';")
        //setResponsePage(classOf[VKPMScreen], if (paramNaviMap != null && !paramNaviMap.equals("")) submitParameters.mergeWith(inputParams) else submitParameters)
      } catch {
        case e: Throwable => log.error("Unable to set the selected values in filter:" + e.printStackTrace())
      }

    } else {
      log.debug("called F8, but no modal.shown ...")
    }

  } // end of doOnExecute

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  } //end of onAbort

}