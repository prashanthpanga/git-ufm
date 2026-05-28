package net.metrosystems.ufm.storeDistribution.comp

import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.storeDistribution.STDScreen
import net.metrosystems.base.web.component.panel.MSFilterPanel
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.storeDistribution.entity.STDFilterEntity
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import scala.collection.JavaConversions._
import collection.JavaConversions._
import org.apache.wicket.ajax.form.{ AjaxFormValidatingBehavior, AjaxFormComponentUpdatingBehavior }
import net.metrosystems.ufm.storeDistribution.entity.STDPanelEntityP

class STDFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: STDScreen) extends MSFilterPanel(id, modal) {

  val puarList = ListBuffer[Int]()
  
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
  
 val puar = inputParams.getValues("paramPUAR").head
 
  
  
  var entity1 = STDFilterEntity(puar.toInt)
  
  val form = new Form("form")
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)
  
  
  val puarcmp = MSDropDownChoice("puarCombo", VarModel(entity1.puar, entity1.puar_=), puarList.distinct.toList, form)
  puarcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      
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
    submitParameters.set("paramPUAR", entity1.puar)
    //To differentiate whether it is from main screen or from filter 
    submitParameters.set("isFromFilter", "true")
    log.info("submitparameter for Storegroup : " + submitParameters)
    ms.yellowPanel.isModalEnabled = false
    target.add(ms.getYellowPanel.modalpanel)
    val url = urlFor(classOf[STDScreen], submitParameters)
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