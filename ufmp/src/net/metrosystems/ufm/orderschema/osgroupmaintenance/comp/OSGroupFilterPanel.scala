package net.metrosystems.ufm.orderschema.osgroupmaintenance.comp

import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{HashMap, ListBuffer}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.markup.html.form.{DropDownChoice, Form}
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.orderschema.osgroupmaintenance.{OSGroupScreen, OSGroupValidation}
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.RootAppConstants


class OSGroupFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, mainPage: OSGroupScreen) extends MSFilterPanel(id, modal) {

  val validate = new OSGroupValidation(mainPage)
  val puarList = new ListBuffer[Int]()
  
  /* Get the date format from the root session */
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat
  val dateFormatDb = RootApp.dateFormat
  val rootSession = getSession().asInstanceOf[RootSession]
  
  
  /* Get country code */
  val country = getSession().asInstanceOf[RootSession].getLocale().getCountry()
  
  /* HashMaps are maintained to track the selected values */
  val assrtProdutMap = new HashMap[String, Int]
  val assrtPuarMap = new HashMap[String, Int]
  val delDCMap = new HashMap[Date, Date]
  
  /* Get the available puar list, it may not have an assortment */
  /*val allEksg = rootSession.getAllEksg
  log.debug("List of allEksg...:" + allEksg)
  allEksg.map(a =>puarList.append(a.eksg))*/
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("mainmenu_orderscheme_main").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = mainPage.screenPuarList.get("mainmenu_orderscheme_main") match {
      case Some(x) => rootSession.getAllEksg.map(assortment => assortment.eksg.toString()).distinct.intersect(mainPage.screenPuarList.get("mainmenu_orderscheme_main").get)
      case None    => rootSession.getAllEksg.map(assortment => assortment.eksg.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }
  
  
  /* Get the list of available Assortments  w.r.t user rights from the database 
  val assrtdbList: List[AssortmentEntity] = rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)
  assrtdbList.map(a => puarList.append(a.puar))*/
   
  /* Read values from page parameters */
  var paramPUAR = inputParams.get("paramPUAR").toString()
  var tempValidFrom = inputParams.get("paramValidFrom").toString()
  
  var paramValidFrom = if (tempValidFrom != null && !tempValidFrom.equals(""))
    dateFormat.parse(tempValidFrom)
  else null
  
  var osgfEnty = OSGroupFilterEntity(if(paramPUAR != null && !paramPUAR.trim.equals("")) paramPUAR.toInt else puarList.head, paramValidFrom)
 
 /** Create Form component and all other components to the form */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  var purArea = new DropDownChoice("puar", VarModel(osgfEnty.puar, osgfEnty.puar_=), puarList.distinct)
  purArea.setOutputMarkupId(true)
  purArea.setNullValid(false)
  f7FocusComp = purArea
  form.add(purArea)  

  val validFrom = new MSRichDateTextField("validFrom", VarModel(osgfEnty.validFrom, osgfEnty.validFrom_=))
  validFrom.setOutputMarkupId(true)
  validFrom.setVisible(true)
  form.add(validFrom)
  
  var isFromOK = false  
  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      val sb = validate.isValidAdlFilterCriteria(osgfEnty)
      if(sb.length() > 0 ) {
        mainPage.showErrorMsg(sb.toString(), target)           
      } else {
        isFromOK = true
        onExecute(target)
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

 /** Start Form processing via Ajax ... . 
  *  be sure that all FormComponents are already added to the form!!! */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");

 /**
  *  Get the assortment for the selected puar
  */
  def buildFreshMap(filterDataList: List[AssortmentEntity]) = {    
  } //end of buildFreshMap

 /**
  * To set the initial values, if any while showing the dialog.
  */
  def setInitialValues(): Unit = {} //end of setInitialValues

  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    if (isFromOK) {
      doOnExecute(target)
    } else {
      val sb = validate.isValidAdlFilterCriteria(osgfEnty)
      if (sb.length() <= 0) doOnExecute(target)
    }
    isFromOK = false
  }//end of onExecute  
    
  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    // if F8 shall be limited to execute only when modal is shown ...    
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      var assName = ""
      try {
        var submitParameters: PageParameters = new PageParameters        
        submitParameters.set("paramPUAR", osgfEnty.puar.toInt)
        submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
        submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
        
        if (validFrom.getModelObject() == null) submitParameters.set("paramValidFrom", "")
        else submitParameters.set("paramValidFrom", dateFormat format (osgfEnty.validFrom))
        
        log.debug("submitparameter for OS: " + submitParameters)
        /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
        //setResponsePage(classOf[OSGroupScreen], submitParameters)
        mainPage.yellowPanel.isModalEnabled = false
        target.add(mainPage.getYellowPanel.modalpanel)
        val url = urlFor(classOf[OSGroupScreen], submitParameters)
        target.appendJavaScript("window.location='" + url + "';")                 
      } catch {
        case e: Throwable => log.error("Unable to set the selected values in filter:" ,e)
      }
    } else {
      log.debug("called F8, but no modal.shown ...")
    }//end of model visibility check.
  }//end of doOnExecute

 /**
  * Will respond for dialog abort.
  */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  }
}//end of StockOrderFilterPanel  class

@serializable
case class OSGroupFilterEntity (var puar: Int, var validFrom: Date) extends Persistable[OSGroupFilterEntity] {	    
	val tablename = ""
}
