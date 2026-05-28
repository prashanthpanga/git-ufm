package net.metrosystems.ufm.storetourmaintenance.com

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.storetourmaintenance.STMScreen
import net.metrosystems.ufm.storetourmaintenance.entity.STMFilterEntity
import net.metrosystems.ufm.storetourmaintenance.entity.STMFilterEntity

class STMFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: STMScreen) extends MSFilterPanel(id, modal) {

  val puarList = ListBuffer[Int]()

  /* Get the date format from the root session */
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    val puars = ms.screenPuarList.get("mainmenu_pricestoregroup") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_pricestoregroup").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }

  var isFromOK = false
  val puar = inputParams.get("paramPUAR").toString()
  val tempOrdDay = inputParams.get("paramOrdDay").toString()

 /* var paramOrdDay = if (!tempOrdDay.equals("") && tempOrdDay != null)
    dateFormat.parse(tempOrdDay)
  else null */

  val form = new Form("form")
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)

  var entity = STMFilterEntity(puar.toInt)

  val puarcmp = MSDropDownChoice("puarCombo", VarModel(entity.puar, entity.puar_=), puarList.distinct.toList, form)
  puarcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {

    }
  })
  
  /*  this field will be enable in future for future valid stores */

 /* val ordDay = new MSRichDateTextField("VFrom", VarModel(entity.validFrom, entity.validFrom_=))
  ordDay.setOutputMarkupId(true)
  form.add(ordDay)*/

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    /**
     *  if no Values are transfered, check if form processing was done
     * and have in Mind that F7/F8 use AJAX  (no form processing by default!)
     */
    (target: AjaxRequestTarget, form: Form[_]) => {
      isFromOK = true
      onExecute(target)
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

  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    doOnExecute(target)

  } //end of onExecute

  def doOnExecute(target: AjaxRequestTarget) {

    // if F8 shall be limited to execute only when modal is shown ...    
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        doRespond(target)
      } catch { case e: Throwable => log.error("Unable to set the selected values in filter:", e) }

    } else { log.debug("called F8, but no modal.shown ...") }

  } // end of doOnExecute

  def doRespond(target: AjaxRequestTarget) {
    log.debug("...called doRespond")
    //stgFilEntity.projektID_=(getselProId)
    var submitParameters: PageParameters = new PageParameters
    submitParameters.set("paramPUAR", entity.puar)
    //submitParameters.set("paramOrdDay", if (entity.validFrom == null) "" else dateFormat format entity.validFrom)
    //To differentiate whether it is from main screen or from filter 
    submitParameters.set("isFromFilter", "true")
    log.info("submitparameter for Storegroup : " + submitParameters)
    ms.yellowPanel.isModalEnabled = false
    target.add(ms.getYellowPanel.modalpanel)
    val url = urlFor(classOf[STMScreen], submitParameters)
    target.appendJavaScript("window.location='" + url + "';")

  } // end of doRespond

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  } //end of onAbort
}