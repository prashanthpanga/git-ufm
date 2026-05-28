package net.metrosystems.ufm.storeordertransfer.comp

import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.storeordertransfer.StOrdTransferScreen
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import scala.collection.mutable.ListBuffer
import scala.collection.JavaConversions.bufferAsJavaList
import java.util.Date
import org.apache.wicket.markup.html.form.DropDownChoice
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.storeordertransfer.entity.StrOrdTransFilterEntity
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink

class StOrdTransFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: StOrdTransferScreen) extends MSFilterPanel(id, modal) {

  /** Get the date format from the root session */
  val dateFormat = ms.rootSession.dateFormat

  /** HashMaps are maintained to track the selected values */
  val puarList = ListBuffer[String]()
  val slList = ListBuffer[String]()

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

 /** Prepare the PUAR List */
 /* for (pa <- assrtdbList) {
    puarList.append(pa.puar.toString)
  } */
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
   /* val z = mainPage.screenPuarList.get("menu_store_order_transfer").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = ms.screenPuarList.get("menu_store_order_transfer") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString).distinct.intersect(ms.screenPuarList.get("menu_store_order_transfer").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString)
    }
    puarList.appendAll(puars.distinct)
  } //end of PUAR list
  slList.append(RootApp.vl.toString())

  /** Read values from page parameters */
  var paramPUAR = inputParams.get("paramPUAR").toString()
  var paramSL = inputParams.get("paramSL").toString()
  var tempOrdDay = inputParams.get("paramOrdDay").toString()
  var paramOrdDay = if (!tempOrdDay.equals("") && tempOrdDay != null) dateFormat.parse(tempOrdDay) else null

  var sotSelEntity = new StrOrdTransFilterEntity(paramSL, paramPUAR, paramOrdDay)

  /**
   * Create Form component and all other components to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  var purArea = new DropDownChoice("puar", VarModel(sotSelEntity.puar, sotSelEntity.puar_=), puarList.distinct)
  purArea.setOutputMarkupId(true)
  purArea.setNullValid(false)
  f7FocusComp = purArea
  form.add(purArea)

  var sL = new DropDownChoice("sl", VarModel(sotSelEntity.sl, sotSelEntity.sl_=), slList)
  sL.setOutputMarkupId(true)
  sL.setNullValid(false)
  f7FocusComp = sL
  form.add(sL)

  val ordDay = new MSRichDateTextField("orderDay", VarModel(sotSelEntity.ordDay, sotSelEntity.ordDay_=))
  ordDay.setOutputMarkupId(true)
  form.add(ordDay)
  
  /** To check whether the given filter criteria is valid or not*/
  def isValidCriteria(fltrEnty: StrOrdTransFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    
    if ((fltrEnty.puar == null || fltrEnty.puar.trim().equals(""))){
      sb = new StringBuffer(ms.getKeyVal("puarMustSel"))
    }else if ((fltrEnty.ordDay == null || fltrEnty.ordDay.equals(""))){
             sb = new StringBuffer(ms.getKeyVal("orddayFailed"))
    }
    sb
  } 

  /** OK button of a dialog */
  var isFromOK = false
  /*var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      //task to do logic
      if (sotSelEntity.isValidCriteria()) {
        isFromOK = true
        onExecute(target)
        log.debug("On Submit :: " + sotSelEntity)
      } else {
        ms.showErrorMsg(ms.getKeyVal("orddayFailed"), target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okSubmitLink)*/
  
    var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      var sbRes = isValidCriteria(sotSelEntity)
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
  val cancelLink = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  form.add(cancelLink)

  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    /** if F8 shall be limited to execute only when modal is shown ... */
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        /** Define PageParameters with new entry params */
        var submitParameters: PageParameters = new PageParameters
        submitParameters.set("paramPUAR", sotSelEntity.puar.toInt)
        submitParameters.set("paramOrdDay", if (sotSelEntity.ordDay == null) "" else dateFormat format sotSelEntity.ordDay toString)
        submitParameters.set("paramSL", sotSelEntity.sl)

        /** To differentiate whether it is from main screen or from filter */
        submitParameters.set("isFromfilter", "true")

        log.debug("submitparameter for Store Order Transfer: " + submitParameters)
        setResponsePage(classOf[StOrdTransferScreen], submitParameters)
      } catch {
        case e: Throwable => log.error("Unable to set the selected values in filter:" ,e)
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
    sotSelEntity = ms.tempFltrEnty
    target.add(getPage())
    modal.close(target)
  }

  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onchange")

  override def onInitialize() {
    super.onInitialize()
    ms.tempFltrEnty = StrOrdTransFilterEntity(paramSL, paramPUAR, paramOrdDay)
  } //end of onInitialize

}