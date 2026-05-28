package net.metrosystems.ufm.storegroup.comp

import scala.collection.JavaConversions._
import collection.JavaConversions._
import scala.collection.JavaConversions.bufferAsJavaList
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.ufm.storegroup.STGScreen
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.{ AjaxFormValidatingBehavior, AjaxFormComponentUpdatingBehavior }
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import org.apache.wicket.markup.html.form.{ Form, DropDownChoice }
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.storegroup.entity.STGFilterEntity
import net.metrosystems.base.util.DateUtil

class STGFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: STGScreen) extends MSFilterPanel(id, modal) {

  val puarList = ListBuffer[Int]()

  var proNameList = ListBuffer[String]()
  var orderType= ListBuffer("Price","Pre-Order")

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /** Prepare the PUAR List */
//  assrtdbList.map(a => puarList.append(a.puar))
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("mainmenu_pricestoregroup").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = ms.screenPuarList.get("mainmenu_pricestoregroup") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_pricestoregroup").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  } 

  val puar = inputParams.getValues("paramPUAR").head
  var proName = inputParams.getValues("paramProName").head.toString()
  var projektID = inputParams.getValues("pid").head.toString()
  var prmOrdType = inputParams.getValues("paramOrderType").head.toString()
  if (projektID == null || projektID.trim() == "") projektID = "0"

  var stgFilEntity = STGFilterEntity(projektID.toInt, puar.toInt, proName,prmOrdType)

  /**
   * Refreshing the assortment list based on the puar value
   */
  val assortList = assrtdbList.filter(elePuar => elePuar.puar == puar.toInt)
  if (assortList.size > 0) buildFreshAssortMap(assortList)

  //if (!assortList.isEmpty && (stgFilEntity.proName == null || stgFilEntity.proName.equals("*") || stgFilEntity.proName.trim.equals("") || getselProId == 0)) setInitialFilterData

  def getselProId() = {
    val selProOption = ms.assrtdbList.filter(elePro => elePro.assrtName.equalsIgnoreCase(stgFilEntity.proName)).headOption
    selProOption match { case Some(x) => selProOption.get.projektID case _ => 0 }
  }

  /**
   *  Get the assortment for the selected puar
   */
  def buildFreshAssortMap(filterDataList: List[AssortmentEntity]) = {
    proNameList.clear(); proNameList.append("")
    for (le <- filterDataList) proNameList += le.assrtName
  } //end of buildFreshMap

  /**
   * Create Form component and all other components
   * to the form
   */

  val form = new Form("form")
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)

  val puarcmp = MSDropDownChoice("puarCombo", VarModel(stgFilEntity.puar, stgFilEntity.puar_=), puarList.distinct.toList, form)

  val assrtcmp = new DropDownChoice("projName", VarModel(stgFilEntity.proName, stgFilEntity.proName_=), proNameList)
  assrtcmp.setOutputMarkupId(true)
  form.add(assrtcmp)
  val typecmp =  MSDropDownChoice("OrderType",VarModel(stgFilEntity.OrdType,stgFilEntity.OrdType_=),orderType.distinct.toList,form, false)
  typecmp.setOutputMarkupId(true)
  typecmp.setNullValid(false)
  form.add(typecmp)

  puarcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      val proList = ms.assrtdbList.filter(elePuar => elePuar.puar == stgFilEntity.puar)
      buildFreshAssortMap(proList)
      if (!proNameList.isEmpty) stgFilEntity.proName_=(proNameList.head)
      stgFilEntity.projektID_=(getselProId)
      target.add(assrtcmp)
    }
  })

  assrtcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      stgFilEntity.projektID_=(getselProId)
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
      val sbRes = ms.validate.isValidFilterCriteria(stgFilEntity)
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
    stgFilEntity.projektID_=(getselProId)
    var submitParameters: PageParameters = new PageParameters
    submitParameters.set("paramPUAR", stgFilEntity.puar)
    submitParameters.set("paramProName", stgFilEntity.proName)
    submitParameters.set("pid", stgFilEntity.projektID.toString())
    submitParameters.set("paramOrderType", stgFilEntity.OrdType)
    //To differentiate whether it is from main screen or from filter 
    submitParameters.set("isFromFilter", "true")
    log.info("submitparameter for Storegroup : " + submitParameters)
    ms.yellowPanel.isModalEnabled = false
    target.add(ms.getYellowPanel.modalpanel)
    val url = urlFor(classOf[STGScreen], submitParameters)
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