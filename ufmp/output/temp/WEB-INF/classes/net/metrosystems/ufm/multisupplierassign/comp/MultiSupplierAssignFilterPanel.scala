package net.metrosystems.ufm.multisupplierassign.comp

import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.multisupplierassign.MultiSupplierAssignScreen
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierAssignSelFilterEntity
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.DropDownChoice
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import scala.collection.JavaConversions._
import collection.JavaConversions._
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierAssignSelFilterEntity
import scala.collection.mutable.HashMap
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierAssignSelFilterEntity
import java.util.regex.Pattern
import net.metrosystems.base.web.RootApp

class MultiSupplierAssignFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: MultiSupplierAssignScreen) extends MSFilterPanel(id, modal) {

  /** Get the date format from the root session */
  val dateFormat = ms.rootSession.dateFormat

val assrtNameList = ListBuffer[String]()

  val puarList = ListBuffer[Int]()
   /** Get the list of available Assortments  w.r.t user rights from the database */
  var assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  if(RootApp.isSTASTypeCheck.equalsIgnoreCase("J")){
    assrtdbList=assrtdbList.filter(ele => (ele.assortType==0 || ele.assortType==1 || ele.assortType==2 || ele.assortType==3))
  }
  else{
  assrtdbList=assrtdbList.filter(ele => (ele.assortType==0 || ele.assortType==1 || ele.assortType==3))
  }
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /** Prepare the PUAR List */
//  assrtdbList.map(a => puarList.append(a.puar))
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("mainmenu_dsdordering").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = ms.screenPuarList.get("menu_multi_supplier_assign") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("menu_multi_supplier_assign").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }
  
   
  /** Get the page parameters */
  var prmPuar = inputParams.get("paramPUAR").toString()
  var prmAssortment = inputParams.get("paramAssortment").toString()
  var prmArtNo = inputParams.get("paramArtNos").toString()
  var prmVarNo = inputParams.get("paramVarNo").toString()
  var prmGebiNo = inputParams.get("paramGebiNo").toString()
  var prmDcNum = inputParams.get("paramDcNum").toString()
  var prmArtDesc = inputParams.get("paramArtDesc").toString()
  var prmWithMultiSupps = inputParams.get("paramMultiSupps").toBoolean()
  var prmOnlyZeros = inputParams.get("paramOnlyZero").toBoolean()
  
    
  var filterEnty = MultiSupplierAssignSelFilterEntity(Option(prmPuar).getOrElse("0").toInt, prmAssortment, prmArtNo,prmArtDesc,prmDcNum ,prmWithMultiSupps ,prmOnlyZeros)

   val assortmentList = assrtdbList.filter(elePuar => elePuar.puar == Option(prmPuar).getOrElse("0").toInt)
   
   
   def getAssortID(proName:String):String={
    var proID=""
    assortmentList.foreach ( ele => if(ele.assrtName.equals(proName)) proID=ele.projektID.toString )
    
    proID
  }
  if (assortmentList.size > 0) buildFreshMap(assortmentList)
  
   /**
  *  Get the assortment for the selected puar
  */
  def buildFreshMap(filterDataList: List[AssortmentEntity]) = {
    assrtNameList.clear()
    assrtNameList+= " "
    for (le <- filterDataList) {
      assrtNameList += le.assrtName
    } //end of for loop     
  } //end of buildFreshMap 
  
  /**
   * Create Form component and all other components
   * to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)
 
  var puar = MSDropDownChoice("puar", VarModel(filterEnty.puar, filterEnty.puar_=), puarList.distinct.toList, form, false)
  puar.setOutputMarkupId(true)
  f7FocusComp = puar
  form.add(puar)
  puar.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      val assortList = assrtdbList.filter(elePuar => elePuar.puar == filterEnty.puar)
      buildFreshMap(assortList)
      target.add(assortment)

    }
   })
   
  assrtNameList.toList
  var assortment = new DropDownChoice("assortment", VarModel(filterEnty.assortment, filterEnty.assortment_=),assrtNameList)
  assortment.setOutputMarkupId(true)
  assortment.setNullValid(false)
  form.add(assortment)
  assortment.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
   })

   val artNo = new MSRichGenTextField("artno", VarModel(filterEnty.artNo, filterEnty.artNo_=))
  artNo.setOutputMarkupId(true)
  form.add(artNo)
 
  val dcNo = new MSRichGenTextField("dcNo", VarModel(filterEnty.dcNum, filterEnty.dcNum_=))
  dcNo.setOutputMarkupId(true)
  form.add(dcNo)
  
  val artDesc = new MSRichGenTextField("artDesc", VarModel(filterEnty.artDescription, filterEnty.artDescription_=))
  artDesc.setOutputMarkupId(true)
  form.add(artDesc)
 
   val multiSupplierCheck = MSCheckBox("multiSupplierCheck", VarModel(filterEnty.multiSuppCheck, filterEnty.multiSuppCheck_=), form)(MSCompSettings(() => true, () => true))

   val zeroQtyCheck = MSCheckBox("zeroQtyCheck", VarModel(filterEnty.zeroQtyCheck, filterEnty.zeroQtyCheck_=), form)(MSCompSettings(() => true, () => true))

  /*var multiSupplierCheck = MSAjaxCheckBox("multiSupplierCheck", VarModel(filterEnty.multiSuppCheck,   
      (bool: Boolean) => {
      filterEnty.multiSuppCheck_=(bool);
    }),
          ajaxFunctDCLevelCheckbox, checkwmc)
 
  val ajaxFunctDCLevelCheckbox = (target: AjaxRequestTarget) => {
  
    
     target.add(checkwmc)
    }
  */

  
 
   var isFromOK = false
  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
       var sbRes = isValidFilterCriteria(filterEnty)
      if(sbRes==null){
        isFromOK = true
        onExecute(target)
      } else {
        ms.showErrorMsg(sbRes.toString(), target)
      }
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
  
  /**
   * Start Form processing via Ajax ... .
   * be sure that all FormComponents are already added to the form!!!
   */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onkeyup");
  
  
  /**
   * To check whether the given filter criteria is valid or not
   */
  def isValidFilterCriteria(fltrEnty: MultiSupplierAssignSelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    val adlFltrNumPattern = Pattern.compile("[<;>;%]?=?[\\d+\\;+\\,+\\' '?]+%?")
    
    if ((fltrEnty.puar == 0 || fltrEnty.puar.toString().trim().equals(""))){
      sb = new StringBuffer(ms.getKeyVal("puarMustSel"))
    }else if (fltrEnty.artNo != null && !fltrEnty.artNo.equalsIgnoreCase("") && adlFltrNumPattern.matcher(fltrEnty.artNo.toString()).matches() == false) {
      sb = new StringBuffer(ms.getKeyVal("pmArtCriteria"))
    } else if (fltrEnty.dcNum != null && !fltrEnty.dcNum.equalsIgnoreCase("") && adlFltrNumPattern.matcher(fltrEnty.dcNum.trim()).matches() == false) {
      sb = new StringBuffer(ms.getKeyVal("pmSupCriteria"))
    }
    sb
  }
  
  
  /** onExecute called when F8 is pressed*/
  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    if (isFromOK) doOnExecute(target)
    else if (isValidFilterCriteria(filterEnty) == null) doOnExecute(target)
    else {
      var sbRes = isValidFilterCriteria(filterEnty)
      ms.showErrorMsg(sbRes.toString(), target)
    }
    isFromOK = false

  } //end of onExecute  

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called doOnExecute")
    /** if F8 shall be limited to execute only when modal is shown ... */
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        doRespond(target)
        log.info("...called doRespond")
      } catch {
        case e: Exception => log.error("Unable to set the selected values in filter:" ,e);
      } //end of try.
    } else {
      log.debug("called F8, but no modal.shown ...")
    } //end of model visibility check.
  } //end of doOnExecute

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    filterEnty = ms.tempFltrEnty
    target.add(getPage())
    modal.close(target)
  } //end of onAbort
  
  
  def doRespond(target: AjaxRequestTarget) = {
    log.info("...called doRespond")
    var submitParameters: PageParameters = new PageParameters
    submitParameters.set("paramPUAR", Option(filterEnty.puar).getOrElse(0))
    submitParameters.set("paramAssortment", filterEnty.assortment)
    submitParameters.set("paramArtNos", if (filterEnty.artNo == null) "" else filterEnty.artNo)
    submitParameters.set("paramDcNum", if (filterEnty.dcNum == null) "" else filterEnty.dcNum)
    submitParameters.set("paramArtDesc", if (filterEnty.artDescription == null) "" else filterEnty.artDescription)
    submitParameters.set("prmMultiSuppsCheck",filterEnty.multiSuppCheck )
     submitParameters.set("prmZeroQtyCheck",filterEnty.zeroQtyCheck )
   
       //To differentiate whether it is from main screen or from filter 
    submitParameters.set("isFromFilter", "true")
    log.info("submitparameter for MultiSupplierAssignFilterPanel: " + submitParameters)
    ms.yellowPanel.isModalEnabled = false
    target.add(ms.getYellowPanel.modalpanel)
    val url = urlFor(classOf[MultiSupplierAssignScreen], submitParameters)
    target.appendJavaScript("window.location='" + url + "';")            
  }
  

  override def onInitialize() {
    super.onInitialize()
    ms.tempFltrEnty = MultiSupplierAssignSelFilterEntity(Option(prmPuar).getOrElse("0").toInt, prmAssortment, prmArtNo,prmArtDesc, prmDcNum,true,false)
  } //end of onInitialize

}