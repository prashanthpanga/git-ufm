package net.metrosystems.ufm.orderimport 

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.util.DateUtil.getNextDayDate
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.orderimport.entity.OIFilterEntity
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.form.upload.FileUploadField
import org.apache.wicket.util.lang.Bytes
import net.metrosystems.ufm.orderimport.process.OIFileProcessor
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.RootAppConstants

/**
 * A panel component which holds the OMFilter information.
 */
class OIFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: OIScreen) extends MSFilterPanel(id, modal) {

  val validate = new OIValidation(ms)
  val dateFormat = ms.rootSession.dateFormat
  val oneDay = 1
  val tomorrow = getNextDayDate()
  var enableUpload = false
  
  /* HashMaps are maintained to track the selected values */
  val assrtNameList = ListBuffer[String]()
  val puarList      = ListBuffer[Int]() 
  
  var vStIdLbl = "several"
  
  /* Prepare the DC list by fetching the existing DCs and sort it */
  var dcDBList = ms.dcDBList.sorted
  
  /* Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.assrtLi
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /* Prepare the PUAR List */
//  assrtdbList.map(a => puarList.append(a.puar) )
  
   /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
   /* val z = ms.screenPuarList.get("mainmenu_order_import").get.map(_.toInt)
    val r = assrtdbList.map(assortment => assortment.puar.toString).distinct*/
    val puars = ms.screenPuarList.get("mainmenu_order_import") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_order_import").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }


  /* Get the page parameters */
  val prmPuar = ms.loadPageParams.get("paramPUAR").toString()
  val pOrderDay =  ms.loadPageParams.get("paramOrderDay").toString()
  var prmOrderDay = if(pOrderDay != null && !pOrderDay.equals("")) dateFormat.parse(pOrderDay) else null
  var fileUploadField:FileUploadField = null
 
  var filterEnty = OIFilterEntity(prmPuar.toInt, prmOrderDay, "")
  
  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc   = (target: AjaxRequestTarget) => { log.debug("********Error occurred**********") }
  
 /*
  * Refreshing the assortment list based on the puar value.
  */
  val assortList = assrtdbList.filter(elePuar => elePuar.puar == prmPuar.toInt)
  if (assortList.size > 0) buildFreshMap(assortList)

 /**
  * Create Form component and all other components
  * to the form
  */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)
  
  var puar = new DropDownChoice("puar", VarModel(filterEnty.puar, filterEnty.puar_=), puarList.distinct)
  puar.setOutputMarkupId(true)
  puar.setNullValid(false)
  f7FocusComp = puar
  form.add(puar)

 
  var isOrdDayEnabled = true
  val ordDay = MSRichDateTextField("ordday", VarModel(filterEnty.loadedDate, filterEnty.loadedDate_=)) (MSCompSettings(() => true, () => isOrdDayEnabled))
  ordDay.setOutputMarkupId(true)
  form.add(ordDay)
  
  
  /**check the ordery date valid or not */
  ordDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) { 
      
    }
  })

   
 /**
  *  On change event on Assortment filed
  */
  puar.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      val assortList = assrtdbList.filter(elePuar => elePuar.puar == filterEnty.puar)
      buildFreshMap(assortList)
  //    target.add(assortment)
    }
  })

  /**
   * To check whether the given filter criteria is valid or not.
   */
  def isValidFilterCriteria(target: AjaxRequestTarget): Boolean = {
      
    var sbRes = new StringBuffer()
    
     /* Check Whether PUAR is valid or not */
    sbRes = validate.isValidPuarCriteria(filterEnty)
    if (sbRes != null) { ms.showErrorMsg(sbRes.toString(), target); return false }
  
    (filterEnty.loadedDate != null && filterEnty.isFutureDate) match {
      case true => {ms.showError("oifutureFilterDate", target); false }
      case false => true
    }
  } //end of doValidate
   
  var isFromOK = false
  /** Responds to OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      if (isValidFilterCriteria(target)) {
     	isFromOK = true
        onExecute(target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okSubmitLink)

  
  /** Responds to Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })

  form.add(lnk)

  

  /**
   *  Get the assortment for the selected puar
   */
  def buildFreshMap(filterDataList: List[AssortmentEntity]) = {
    assrtNameList.clear()
    for (le <- filterDataList.sortBy(_.projektID)) {
      assrtNameList += le.assrtName
    } //end of for loop     
  } //end of buildFreshMap 

  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    doOnExecute(target)
    isFromOK = false    
  } //end of onExecute  

  
  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    /* if F8 shall be limited to execute only when modal is shown ... */    
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      var assName = ""
      try {
        /* Define PageParameters with new entry params */
        var submitParameters: PageParameters = new PageParameters 
        submitParameters.set("paramPUAR", filterEnty.puar.toInt)
        submitParameters.set("paramAssortment", "")
        submitParameters.set("paramOrderDay", if(filterEnty.loadedDate == null) "" else dateFormat format filterEnty.loadedDate toString)

        /* To differentiate whether it is from main screen or from filter */ 
        submitParameters.set("isFromfilter", "true")
        
        submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
        submitParameters.set("tranEnd", RootAppConstants.TRANS_END)

        log.debug("submitparameter for OM: " + submitParameters)
        setResponsePage(classOf[OIScreen], submitParameters)
      } catch {
        case e:Throwable => log.error("Unable to set the selected values in filter:" ,e)
      }//end of try.
    } else {
      log.debug("called F8, but no modal.shown ...")
    } //end of model visibility check.
  }//end of doOnExecute
 
 /**
  * Will respond for dialog abort.
  */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  }
  
  
  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
} // end of StockOrderFilterPanel  class 
