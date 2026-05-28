package net.metrosystems.ufm.palfactor.comp

import net.metrosystems.ufm.palfactor.PalFactorScreen
import scala.collection.JavaConversions._
import collection.JavaConversions._
import net.metrosystems.base.web.component.panel.MSFilterPanel
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.model.VarModel
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.base.util.UFMLogger.log
import java.util.Date
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.ufm.palfactor.entity.PalFactorSelFilterEntity
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.form.DropDownChoice
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink

class PalFactorFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: PalFactorScreen) extends MSFilterPanel(id, modal) {
  val assrtNameList = ListBuffer[String]()
  val puarList = ListBuffer[Int]()
  val dateFormat = RootApp.dateFormat

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /** Prepare the PUAR List */
//  assrtdbList.map(a => puarList.append(a.puar))
//  assrtdbList.map(a => assortmentList.append(a.assrtName))
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("mainmenu_palfactormaintenance").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = ms.screenPuarList.get("mainmenu_palfactormaintenance") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_palfactormaintenance").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
//    puarList.appendAll(puars.distinct)
    puars.foreach { ele => puarList += ele.toInt }
  } 



  
  /** Get the page parameters */
  var prmPuar = inputParams.get("paramPUAR").toString()
  var prmAssortment = inputParams.get("paramAssortment").toString()
  var prmArtNos = inputParams.get("paramArtNos").toString()
  var prmArtVariant = inputParams.get("paramArtVariant").toString()
  var prmArtBundle = inputParams.get("paramSupBundle").toString()
  var prmSupNos = inputParams.get("paramSupNos").toString()
  var prmBlockingCode = inputParams.get("paramBlockingCode").toString()
  var filterEnty = PalFactorSelFilterEntity(Option(prmPuar).getOrElse("0").toInt, prmAssortment, prmArtNos, prmArtVariant, prmArtBundle, prmSupNos,prmBlockingCode)

  val assortmentList = assrtdbList.filter(elePuar => elePuar.puar == Option(prmPuar).getOrElse("0").toInt)
  if (assortmentList.size > 0) buildFreshMap(assortmentList)

  /**
   * Create Form component and all other components
   * to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  val puarMSCSettings = (MSCompSettings(() => true, () => !ms.isArtTermAvailable()))
  var puar = MSDropDownChoice("puar", VarModel(filterEnty.puar, filterEnty.puar_=), puarList.distinct.toList, form, false)(puarMSCSettings)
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
   
  val blockingCodeValues = List("0 + 2", "0", "2", "3 + 4", "5", " ")
  val blockingCodeMSCSettings = (MSCompSettings(() => true, () => !ms.isArtTermAvailable()))
  var blockingCode = MSDropDownChoice("blockingCode", VarModel(filterEnty.blockingCode, filterEnty.blockingCode_=), blockingCodeValues, form, false)(blockingCodeMSCSettings)
  blockingCode.setOutputMarkupId(true)
  form.add(blockingCode)
 
  
  val assortmentMSCSettings = (MSCompSettings(() => true, () => !ms.isArtTermAvailable()))
  assrtNameList.toList
  var assortment =new DropDownChoice("assortment", VarModel(filterEnty.assortment, filterEnty.assortment_=),assrtNameList)
  assortment.setOutputMarkupId(true)
  form.add(assortment)
  assortment.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
   })

  val artNos = new MSRichGenTextField("artnos", VarModel(filterEnty.artNos, filterEnty.artNos_=))
  artNos.setOutputMarkupId(true)
  form.add(artNos)

  val artVariant = new MSRichGenTextField("variant", VarModel(filterEnty.variant, filterEnty.variant_=))
  artVariant.setOutputMarkupId(true)
  form.add(artVariant)

  val artBundle = new MSRichGenTextField("bundle", VarModel(filterEnty.bundle, filterEnty.bundle_=))
  artBundle.setOutputMarkupId(true)
  form.add(artBundle)

  val supNos = new MSRichGenTextField("supNos", VarModel(filterEnty.supNos, filterEnty.supNos_=))
  supNos.setOutputMarkupId(true)
  form.add(supNos)

  /** To add the enter key behavior */
  // form.add(new RuturnBehavior(onExecute))

  var isFromOK = false
  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      var sbRes = ms.validate.isValidFilterCriteria(filterEnty)
      if (sbRes == null) {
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

  /** onExecute called when F8 is pressed*/
  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    var sbRes = null
    if (isFromOK) doOnExecute(target)
    else if (ms.validate.isValidFilterCriteria(filterEnty) == null) doOnExecute(target)
    else {
      var sbRes = ms.validate.isValidFilterCriteria(filterEnty)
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
    submitParameters.set("paramArtNos", if (filterEnty.artNos == null) "" else filterEnty.artNos)
    submitParameters.set("paramArtVariant", if (filterEnty.variant == null) "" else filterEnty.variant)
    submitParameters.set("paramSupBundle", if (filterEnty.bundle == null) "" else filterEnty.bundle)
    submitParameters.set("paramSupNos", if (filterEnty.supNos == null) "" else filterEnty.supNos)
    submitParameters.set("paramBlockingCode", filterEnty.blockingCode)
    //To differentiate whether it is from main screen or from filter 
    submitParameters.set("isFromFilter", "true")
    log.info("submitparameter for Pal Factor maintenance screen: " + submitParameters)
    /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
    // setResponsePage(classOf[PalFactorScreen], submitParameters)
    ms.yellowPanel.isModalEnabled = false
    target.add(ms.getYellowPanel.modalpanel)
    val url = urlFor(classOf[PalFactorScreen], submitParameters)
    target.appendJavaScript("window.location='" + url + "';")            
  }
  

  override def onInitialize() {
    super.onInitialize()
    ms.tempFltrEnty = PalFactorSelFilterEntity(Option(prmPuar).getOrElse("0").toInt, prmAssortment, prmArtNos, prmArtVariant, prmArtBundle, prmSupNos,prmBlockingCode)
  } //end of onInitialize

  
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

}