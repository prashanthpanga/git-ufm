package net.metrosystems.ufm.pricemaintenance.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.pricemaintenance.entity.PMSelFilterEntity
import net.metrosystems.ufm.pricemaintenance.PMScreen
import org.apache.wicket.ajax.markup.html.AjaxLink
import java.util.Date
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink

class PMFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: PMScreen) extends MSFilterPanel(id, modal) {

  val puarList = ListBuffer[Int]()
  val dateFormat = RootApp.dateFormat

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /** Prepare the PUAR List */
//  assrtdbList.map(a => puarList.append(a.puar))
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    val z = ms.screenPuarList.get("mainmenu_buyingpricemaintenance").get.map(_.toInt)
    val r = assrtdbList.map(assortment => assortment.puar.toString).distinct
    val puars = ms.screenPuarList.get("mainmenu_buyingpricemaintenance") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_buyingpricemaintenance").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }  
  
  /** Get the page parameters */
  var prmPuar = inputParams.get("paramPUAR").toString()
  var pValidFrom = inputParams.get("paramValidFrom").toString()

  var prmValidFrom: Date = null

  (pValidFrom != null & !pValidFrom.equals("")) match {
    case true => try {
      prmValidFrom = dateFormat.parse(pValidFrom)
    } catch {
      case _:Throwable => log.error("Unable to parse the date:" + prmValidFrom);
    } //end of try.
    case _ => null
  }

  var prmBubpToCB = inputParams.get("paramBubpToCB").toBoolean()
  var prmArtNos = inputParams.get("paramArtNos").toString()
  var prmArtDesc = inputParams.get("paramArtDesc").toString()
  var prmSupNos = inputParams.get("paramSupNos").toString()
  var prmSupName = inputParams.get("paramSupName").toString()

  var filterEnty = PMSelFilterEntity(prmPuar.toInt, prmValidFrom, prmBubpToCB, prmArtNos, prmArtDesc, prmSupNos, prmSupName)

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
  puar.setNullValid(false)
  f7FocusComp = puar
  form.add(puar)

  val validFrom = new MSRichDateTextField("validFrom", VarModel(filterEnty.validFrom, filterEnty.validFrom_=))
  validFrom.setOutputMarkupId(true)
  form.add(validFrom)

  val artNos = new MSRichGenTextField("artnos", VarModel(filterEnty.artNos, filterEnty.artNos_=))
  artNos.setOutputMarkupId(true)
  form.add(artNos)

  val artDesc = new MSRichGenTextField("artdesc", VarModel(filterEnty.artDesc, filterEnty.artDesc_=))
  artDesc.setOutputMarkupId(true)
  form.add(artDesc)

  val supNos = new MSRichGenTextField("supNos", VarModel(filterEnty.supNos, filterEnty.supNos_=))
  supNos.setOutputMarkupId(true)
  form.add(supNos)

  val supName = new MSRichGenTextField("supName", VarModel(filterEnty.supName, filterEnty.supName_=))
  supName.setOutputMarkupId(true)
  form.add(supName)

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
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");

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
    submitParameters.set("paramPUAR", filterEnty.puar.toInt)
    submitParameters.set("paramValidFrom", if (filterEnty.validFrom == null) "" else ms.df format filterEnty.validFrom toString)
    submitParameters.set("paramBubpToCB", ms.CheckBubpToCB(filterEnty.puar.toInt))
    submitParameters.set("paramArtNos", if (filterEnty.artNos == null) "" else filterEnty.artNos)
    submitParameters.set("paramArtDesc", if (filterEnty.artDesc == null) "" else filterEnty.artDesc)
    submitParameters.set("paramSupNos", if (filterEnty.supNos == null) "" else filterEnty.supNos)
    submitParameters.set("paramSupName", if (filterEnty.supName == null) "" else filterEnty.supName)
    //To differentiate whether it is from main screen or from filter 
    submitParameters.set("isFromFilter", "true")
    if(inputParams.get("isAA")!=null && !inputParams.get("isAA").isEmpty()) dosetSubmitParameters(submitParameters)
    log.info("submitparameter for Price maintenance screen: " + submitParameters)
    /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
    // setResponsePage(classOf[PMScreen], submitParameters)
    ms.yellowPanel.isModalEnabled = false
    target.add(ms.getYellowPanel.modalpanel)
    val url = urlFor(classOf[PMScreen], submitParameters)
    target.appendJavaScript("window.location='" + url + "';")            
  }
  
  def dosetSubmitParameters(submitParameters: PageParameters):PageParameters={
    submitParameters.set("isAA", "true")
    submitParameters.set("isAAFilter", "true")
    submitParameters.set("eksg", filterEnty.puar.toInt)
    submitParameters.set("paramPuar", inputParams.get("paramPuar"))
    submitParameters.set("paramProName", inputParams.get("paramProName"))
    submitParameters.set("paramProId", inputParams.get("paramProId"))
    submitParameters.set("paramSgNr",if (inputParams.get("paramSgNr").isNull()) "" else inputParams.get("paramSgNr"))
    submitParameters.set("paramAaArtNos", if (inputParams.get("paramAaArtNos").isNull()) "" else inputParams.get("paramAaArtNos"))
    submitParameters.set("paramAaArtDesc", if (inputParams.get("paramAaArtDesc").isNull()) "" else inputParams.get("paramAaArtDesc"))
    submitParameters.set("artnr", if (inputParams.get("artnr").isNull()) "0" else inputParams.get("artnr") )
    submitParameters.set("varnr", if (inputParams.get("varnr").isNull()) "0" else inputParams.get("varnr"))
    submitParameters.set("gebinr", if (inputParams.get("gebinr").isNull()) "0" else inputParams.get("gebinr"))
   submitParameters 
  }

  override def onInitialize() {
    super.onInitialize()
    ms.tempFltrEnty = PMSelFilterEntity(prmPuar.toInt, prmValidFrom, prmBubpToCB, prmArtNos, prmArtDesc, prmSupNos, prmSupName)
  } //end of onInitialize

} // end of PMFilterPanel  class 
