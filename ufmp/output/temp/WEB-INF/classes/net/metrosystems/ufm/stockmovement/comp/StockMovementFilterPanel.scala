package net.metrosystems.ufm.stockmovement.comp

import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.stockmovement.StockMovementScreen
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
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import scala.collection.mutable.ArrayBuffer
import net.metrosystems.ufm.stockmovement.entity.StockMovementFilterEntity
import net.metrosystems.base.util.DateUtil
import org.apache.wicket.markup.html.form.ListMultipleChoice
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.checkbox.MSCheckBox

class StockMovementFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: StockMovementScreen) extends MSFilterPanel(id, modal) {

  /** Get the date format from the root session */
  val dateFormat = ms.rootSession.dateFormat

  /** HashMaps are maintained to track the selected values */
  val puarList = ListBuffer[Int]()
  val slList = ListBuffer[String]()

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)
  
  /** Prepare the PUAR List */
/*  for (pa <- assrtdbList) {
    puarList.append(pa.puar)
  } */
  
   /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("menu_stock_movement").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = ms.screenPuarList.get("menu_stock_movement") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("menu_stock_movement").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }  //end of PUAR list
  
  slList.append(RootApp.vl.toString())

  val dcDBList = ListBuffer[String]()
  var sortDCDBList = ListBuffer[String]()
  val dcMD = RootApp.proxyMD.getDCInfoMap()

  dcMD.foreach(eleDC => {
    dcDBList.append(eleDC._2.dcNr.toString())
  })

  var selectedVals = ArrayBuffer[String]()
  val ordTypeList = ListBuffer("",RootAppConstants.STOC_TYP,RootAppConstants.STAS_TYP,RootAppConstants.PRED_TYP,RootAppConstants.BBST_TYP)

  /*
   * Sorting the DC's list
   */
  if (dcDBList.size > 0) sortDCDBList = dcDBList.sortWith((a, b) => a.compareTo(b) < 0)

  /** Read values from page parameters */
  var paramPUAR = inputParams.get("paramPUAR").toString()
  var paramArtNr = inputParams.get("paramArtNr").toString()
  var paramSubSysNr = inputParams.get("paramSubSysNr").toString()
  var tempFromDay = inputParams.get("paramFromDay").toString()
  var paramFromDay = if (!tempFromDay.equals("") && tempFromDay != null) dateFormat.parse(tempFromDay) else null
  var tempUntilDay = inputParams.get("paramUntilDay").toString()
  var paramUntilDay = if (!tempUntilDay.equals("") && tempUntilDay != null) dateFormat.parse(tempUntilDay) else null
  var paramOrdType = inputParams.get("paramOrdType").toString()
  
  val listvalsAsString = inputParams.get("paramDcList").toString()
  if (listvalsAsString != null && listvalsAsString.length() > 0) {
    selectedVals.clear()
    listvalsAsString.split(",").foreach((s: String) => selectedVals.add(s.trim))
  } else {
    selectedVals.clear()
  }


  var smFilterEntity = StockMovementFilterEntity(paramPUAR.toInt, selectedVals, paramArtNr, paramSubSysNr, "", "", "")
  smFilterEntity.fromDay_=(DateUtil.dateFormat.parse(tempFromDay)); smFilterEntity.untilDay_=(DateUtil.dateFormat.parse(tempUntilDay));smFilterEntity.ordType_=(paramOrdType)
  
  /*
  * Setting the default value on load.
  */
  if(smFilterEntity.dcList.isEmpty){
    var defaultValue = ArrayBuffer[String]()
    if(sortDCDBList.size>0) {
    defaultValue.append(sortDCDBList.get(0))
      smFilterEntity.dcList_=(defaultValue)
    }
  }

  /**
   * Create Form component and all other components to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  var purArea = new DropDownChoice("puar", VarModel(smFilterEntity.puar, smFilterEntity.puar_=), puarList.distinct)
  purArea.setOutputMarkupId(true)
  purArea.setNullValid(false)
  f7FocusComp = purArea
  form.add(purArea)

  var dcList = new ListMultipleChoice[String]("dcList", VarModel.forList(smFilterEntity.dcList), sortDCDBList)
  dcList.setOutputMarkupId(true)
  f7FocusComp = dcList
  form.add(dcList)

  val artNr = new MSRichGenTextField("artNr", VarModel(smFilterEntity.artNr, smFilterEntity.artNr_=))
  artNr.setOutputMarkupId(true)
  form.add(artNr)

  val subSysNr = new MSRichGenTextField("subSysNr", VarModel(smFilterEntity.subSysNr, smFilterEntity.subSysNr_=))
  subSysNr.setOutputMarkupId(true)
  form.add(subSysNr)

  val ordDay = new MSRichDateTextField("orderDay", VarModel(smFilterEntity.fromDay, smFilterEntity.fromDay_=))
  ordDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if(smFilterEntity.fromDay == null){ smFilterEntity.fromDay_=(DateUtil.today);target add ordDay}
      
    }
  })
  ordDay.setOutputMarkupId(true)
  form.add(ordDay)

  val delDay = new MSRichDateTextField("delDay", VarModel(smFilterEntity.untilDay, smFilterEntity.untilDay_=))
   delDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if(smFilterEntity.untilDay == null) {smFilterEntity.untilDay_=( DateUtil.today); target add delDay}
    }
  })
  delDay.setOutputMarkupId(true)
  form.add(delDay)
  

  /** OK button of a dialog */
  var isFromOK = false
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      //task to do logic
      val sbRes = isValidFilterCriteria(smFilterEntity)
      if (sbRes == null) {
        isFromOK = true
        onExecute(target)
        log.debug("On Submit :: " + smFilterEntity)
      } else {
        ms.showErrorMsg( sbRes.toString(), target)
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
        submitParameters.set("paramPUAR", smFilterEntity.puar.toInt)
        submitParameters.set("paramFromDay", if (smFilterEntity.fromDay == null) "" else dateFormat format smFilterEntity.fromDay toString)
        submitParameters.set("paramDcList", if (smFilterEntity.dcList.size > 0) smFilterEntity.dcList.mkString(",") else "")
        submitParameters.set("paramArtNr", if (smFilterEntity.artNr == null) "" else smFilterEntity.artNr)
        submitParameters.set("paramSubSysNr", if (smFilterEntity.subSysNr == null) "" else smFilterEntity.subSysNr)
        submitParameters.set("paramUntilDay", if (smFilterEntity.untilDay == null) "" else dateFormat format smFilterEntity.untilDay toString)
        submitParameters.set("paramOrdType", if(smFilterEntity.ordType == null)"" else smFilterEntity.ordType)

        /** To differentiate whether it is from main screen or from filter */
        submitParameters.set("isFromfilter", "true")

        log.debug("submitparameter for Stock movement screen: " + submitParameters)
        setResponsePage(classOf[StockMovementScreen], submitParameters)
      } catch {
        case e: Throwable => log.error("Unable to set the selected values in filter:" ,e)
      } //end of try.
    } else {
      log.debug("called F8, but no modal.shown ...")
    } //end of model visibility check.
  } //end of doOnExecute

  def isValidFilterCriteria(smEntity: StockMovementFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if (smEntity.puar == 0) sb = new StringBuffer(ms.getKeyVal("puarReq"))
    else if (smEntity.dcList.size <= 0) sb = new StringBuffer(ms.getKeyVal("dcReq"))
    else if ((smEntity.artNr == null || smEntity.artNr.isEmpty() || smEntity.artNr.trim.size <= 0) && (smEntity.subSysNr == null || smEntity.subSysNr.isEmpty() || smEntity.subSysNr.trim.size <= 0))
      sb = new StringBuffer(ms.getKeyVal("artNrorSubSysNrReq"))
    else if (smEntity.artNr != null && smEntity.artNr.trim.size > 0 && !isValidNr(smEntity.artNr)) sb = new StringBuffer(ms.getKeyVal("validArtNrReq"))
    else if (smEntity.subSysNr != null && smEntity.subSysNr.trim.size > 0 && !isValidNr(smEntity.subSysNr)) sb = new StringBuffer(ms.getKeyVal("validsubSysNrReq"))
    else if (smEntity.suppNr != null && !(smEntity.suppNr.trim().equals("")) && !isValidAdlCriteriaString(smEntity.suppNr)) sb = new StringBuffer(ms.getKeyVal("adlFilCriteriaIsNotValid"))
    else if (smEntity.ordNr != null && !(smEntity.ordNr.trim().equals("")) && !isValidAdlCriteriaString(smEntity.ordNr)) sb = new StringBuffer(ms.getKeyVal("adlFilCriteriaIsNotValid"))
    else if ((smEntity.untilDay.compareTo(smEntity.fromDay) < 0) )sb = new StringBuffer(ms.getKeyVal("notValidDate"))
    else if ((smEntity.fromDay.compareTo(DateUtil.getShiftedDay(DateUtil.today, -30)) < 0) || (smEntity.untilDay.compareTo(DateUtil.getShiftedDay(DateUtil.today, -30)) < 0))sb = new StringBuffer(ms.getKeyVal("dateRangeNotValid"))
    else sb = null
    sb
  } //end of isValidSupCriteria

  def isValidNr(criteria: String): Boolean = {
    var isNum = true
    try { criteria.toInt } catch { case e: Throwable => { isNum = false } }
    isNum
  } //end of isValidAdlFilterString

  def isValidAdlCriteriaString(criteria: String): Boolean = {
    var isNum = true
    val wordsArray = criteria.split("[ ,;]+")
    for (word <- wordsArray) try { word.toInt } catch { case e: Throwable => { isNum = false } }
    isNum
  } //end of isValidAdlFilterString

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    //smFilterEntity = ms.tempFltrEnty
    target.add(getPage())
    ms.removeMsg(target)
    modal.close(target)
  }

  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onchange")

  override def onInitialize() {
    super.onInitialize()
    //ms.tempFltrEnty = StrOrdTransFilterEntity(paramSL, paramPUAR, paramOrdDay)
  } //end of onInitialize

}