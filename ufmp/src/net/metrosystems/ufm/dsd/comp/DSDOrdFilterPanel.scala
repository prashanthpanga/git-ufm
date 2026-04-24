package net.metrosystems.ufm.dsd.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.dsd.DSDOrdScreen
import net.metrosystems.ufm.dsd.entity.DSDOrdGlue
import net.metrosystems.ufm.dsd.entity.DSDOrdSelFilterEntity
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
import java.util.Date
import net.metrosystems.ufm.ordermaintenance.entity.OMDeldayValidationEntity
import net.metrosystems.ufm.ordermaintenance.comp.OMDeldayValidationPanel
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.base.util.DateUtil

class DSDOrdFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: DSDOrdScreen) extends MSFilterPanel(id, modal) {
  this.setOutputMarkupId(true)
  val dateFormat = RootApp.dateFormat
  val puarList = ListBuffer[Int]()
  val slList = ListBuffer[Int]().+=(RootApp.vl)
  var sidList = ListBuffer[String]()
  val rootSession = getSession().asInstanceOf[RootSession]
  lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()
  val realholidays=RootApp.holidayList
  
  /** Prepare the STORE List */
  ms.storeInfo.toList.sortWith((a, b) => a._1 < b._1).map(a => sidList.+=((a._1.toString) + " - " + (a._2)).toString)
  var ordersLb = ListBuffer[String]()

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /** Prepare the PUAR List */
//  assrtdbList.map(a => puarList.append(a.puar))
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("mainmenu_dsdordering").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = ms.screenPuarList.get("mainmenu_dsdordering") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_dsdordering").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }

  /** Get the page parameters */
  var prmPuar = inputParams.get("paramPUAR").toString()
  var prmSL = inputParams.get("paramSL").toString()
  var prmSid = inputParams.get("paramSid").toString()
  var prmSidName = inputParams.get("paramSidName").toString()
  var pDelDay = inputParams.get("paramDelDay").toString()
  var prmDelDay = if (pDelDay != null && !pDelDay.equals("")) dateFormat.parse(pDelDay) else null
  //var prmDelDay = if (pDelDay != null && !pDelDay.equals("")) dateFormat.parse(pDelDay) else today

  /*var pOrdDay = inputParams.get("paramOrderDay").toString()
  var prmOrdDay = if (pOrdDay != null && !pOrdDay.equals("")) dateFormat.parse(pOrdDay) else DateUtil.today*/

  var prmSupNo = inputParams.get("paramSupNo").toString()
  var prmSupName = inputParams.get("paramSupName").toString()
  var prmOrdsLst = inputParams.get("paramOrdsLst").toString()
  var prmOrdNo = inputParams.get("paramOrdNoInCondition").toString()
  var prmArtNos = inputParams.get("paramArtNos").toString()
  var prmSubsysNos = inputParams.get("paramSubsysNos").toString()
  var prmArtDesc = inputParams.get("paramArtDesc").toString()
  var prmsidsname = prmSid +" - " + prmSidName

  var filterEnty = DSDOrdSelFilterEntity(prmSL.toInt, prmPuar.toInt, prmSid.toInt, prmSidName,prmsidsname, prmDelDay, prmSupNo, prmSupName, prmOrdNo, prmArtNos,prmSubsysNos, prmArtDesc, prmOrdsLst)
  var delDayfrom :Date= filterEnty.delDay
  /**Get the existing order numbers from data base and filled in order list*/
  initializeOrdList()
  

  def initializeOrdList() = {
    ordersLb.clear()
    if (filterEnty.supNo != null && !filterEnty.supNo.trim().equals("")) {
      ordersLb.++=(getDsdGlue.getPossibleDsdOrdsList)
      ordersLb.foreach(ord => {
        if (ord.indexOf(filterEnty.orderNo) >= 0)
          filterEnty.ordLst_=(ord.toString())
      })
      if (filterEnty.orderNo == null || filterEnty.orderNo.trim().equals("")) filterEnty.ordLst_=("")
    }
    if(filterEnty.sidWithName!= null && !filterEnty.sidWithName.trim().equals("")){
      sidList.foreach(sid => {
    	  if(sid.equalsIgnoreCase(prmsidsname))
    	    filterEnty.sidWithName_=(sid)
      })
  }
  }

  /**
   * Create Form component and all other components
   * to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)
  var modals = new MSModalWindow("modals")
  modals.setOutputMarkupId(true)
  modals.setOutputMarkupPlaceholderTag(true)
  form.add(modals)

  var puar = new DropDownChoice("puar", VarModel(filterEnty.puar, filterEnty.puar_=), puarList.distinct)
  puar.setOutputMarkupId(true)
  puar.setNullValid(false)
  f7FocusComp = puar
  form.add(puar)

  var sl = new DropDownChoice("sl", VarModel(filterEnty.sl, filterEnty.sl_=), slList)
  sl.setOutputMarkupId(true)
  sl.setNullValid(false)
  form.add(sl)

  var sidWithName = new DropDownChoice("sid", VarModel(filterEnty.sidWithName, filterEnty.sidWithName_=), sidList)
  sidWithName.setOutputMarkupId(true)
  sidWithName.setNullValid(false) 
  form.add(sidWithName)

  val delDay = new MSRichDateTextField("delday", VarModel(filterEnty.delDay, filterEnty.delDay_=))
  delDay.setOutputMarkupId(true)
  form.add(delDay)
   
  var dsdDelDaySearchBtn = MSAjaxSubmitLink("dsdDelDaySearchBtn", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      ms.removeMsg(target)
        reloadSimpleOrdsList(target)
        target.appendJavaScript("Wicket.Window.get().center();")
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.error("Error occured")
    })
  
  form.add(dsdDelDaySearchBtn)

  val supSrchForm = new DSDOrdSupSrchPanel("supSrchForm", filterEnty, ms,form)
  supSrchForm.setOutputMarkupId(true)
  form.add(supSrchForm)

  var ordStatus = new DropDownChoice("ordStatus", VarModel(filterEnty.ordLst, filterEnty.ordLst_=), ordersLb)
  ordStatus.setOutputMarkupId(true)
  ordStatus.setNullValid(true)
  form.add(ordStatus)

  var dsdOrdLstBtn = MSAjaxSubmitLink("dsdOrdLstBtn", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      ms.removeMsg(target)
      val sbRes = ms.validate.isValidOrdLstCriteria(filterEnty)
      if (sbRes == null) {
        reloadOrdsList(target)
        target.appendJavaScript("Wicket.Window.get().center();")
      } else {
        ms.showErrorMsg(sbRes.toString(), target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.error("Error occured")
    })
    
  dsdOrdLstBtn.setOutputMarkupId(true)
  form.add(dsdOrdLstBtn)
  
   /**
   * to reload orders list field
   */
  def reloadOrdsList(target: AjaxRequestTarget) {
    ordersLb.clear()
    ordersLb.++=(getDsdGlue.getPossibleDsdOrdsList)
    if (ordersLb.isEmpty) ms.showInfo("noOrders_delDay", target)
    target.add(ordStatus); filterEnty.ordLst_=(""); filterEnty.orderNo_=(""); target.add(orderNo)
    log.debug("DSD order list is " + ordersLb.toString())
  }
  def reloadSimpleOrdsList(target: AjaxRequestTarget) {
    ordersLb.clear()
    ordersLb.++=(getDsdGlue.getSimpleDsdOrdsList)
    if (ordersLb.isEmpty) ms.showInfo("noOrders_delDay", target)
    target.add(ordStatus); filterEnty.ordLst_=(""); filterEnty.orderNo_=(""); target.add(orderNo)
    log.debug("DSD order list is " + ordersLb.toString())
  }
  
 /** To add the enter key behavior */
//#W6_S  
//  form.add(new RuturnBehavior(onExecute))
  form.add(KeyBehavior(13, onExecute))
//#W6_E  

  var orderNo = MSRichGenTextField[String]("ordNo", VarModel(filterEnty.orderNo, filterEnty.orderNo_=), form)
  orderNo.setOutputMarkupId(true)

  val artNos = new MSRichGenTextField("artnos", VarModel(filterEnty.artNos, filterEnty.artNos_=))
  artNos.setOutputMarkupId(true)
  form.add(artNos)
  
  val subsysNos = new MSRichGenTextField("subsysNos", VarModel(filterEnty.subsysNos, filterEnty.subsysNos_=))
  subsysNos.setOutputMarkupId(true)
  form.add(subsysNos)

  val artDesc = new MSRichGenTextField("artdesc", VarModel(filterEnty.artDesc, filterEnty.artDesc_=))
  artDesc.setOutputMarkupId(true)
  form.add(artDesc)

  /**
   *  On change event on PUAR
   */
  puar.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if(!sidList.isEmpty){filterEnty.sidWithName = sidList.head
      filterEnty.supNo_=(""); filterEnty.supName_=("")
      target.add(sidWithName); target.add(supSrchForm)
      supSrchForm.clearSupBlock(target)
      //Clear the order list field
      clearOrderFields(target)
      }
    }
  })
  
  /**
   *  On change event on SL dropdown
   */
  sl.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      clearOrderFields(target)
    }
  })

  /**
   *  On change event on SID dropdown
   */
  sidWithName.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      filterEnty.sid_= (filterEnty.sidWithName.split("-").head.trim().toInt)
      
      //changed string last to tail to get generate the full name of the store 
    filterEnty.sidName_=(filterEnty.sidWithName.split("-").tail.mkString("-").trim())
      clearOrderFields(target)
    }
  })

  /**
   *  On change event on delivery day date field
   */
  delDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      clearOrderFields(target)
      
      /*if((DateUtil.isPastDate(filterEnty.delDay))){
      filterEnty.delDay= DateUtil.getDate(pDelDay) 
            target.add(delDay)
      }*/
      
      ms.removeMsg(target)
      val  validateTuple = check4SIdDeldates(filterEnty.delDay)
      if(validateTuple._1 && (!DateUtil.isPastDate(filterEnty.delDay)))
      showDSDDelDayModal(target, modals,delDayfrom,validateTuple)
    }
  })

  /**
   *  On change event on Orders List dropdown
   */
  ordStatus.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      try {
        filterEnty.orderNo_=(filterEnty.ordLst.substring(0, filterEnty.ordLst.indexOf(" - ")))
      } catch {
        case e: Exception => filterEnty.orderNo_=("")
      }
      target.add(orderNo)
    }
  })

  /**
   *  On change event on Order No textbox
   */
  orderNo.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      filterEnty.ordLst_=(""); target.add(ordStatus)
    }
  })

  /**Clear the order list and order no text box*/
  def clearOrderFields(target: AjaxRequestTarget): Unit = {
    ordersLb.clear(); target.add(ordStatus)
    filterEnty.orderNo_=(""); target.add(orderNo)
  }
  def saturdayCheck(date:Date):Boolean={  
    if(DateUtil.isSaturday(date)){  
      !actualParamConfig.satIsDeliveryDay
     } 
     else false
  }
  
  def sundayCheck(date:Date):Boolean={   
    if(DateUtil.isSunday(date)){
      !actualParamConfig.sunIsDeliveryDay
      }
      else false
  }
  def holidayCheck(date:Date):Boolean={   
   if (realholidays.contains(date)){
         if(actualParamConfig.noDeliveryOnHoliday) true
         else false
         }
   else false            
  }

def check4SIdDeldates(result:Date): (Boolean, Date, Date) = {
    var checkSIdDelday: (Boolean, Date, Date) = null
    try {
      val selFLEnty = ms.getSelFilterEntity()
      var isHoliday:Boolean = saturdayCheck(result) || sundayCheck(result) || holidayCheck(result)
      var modifiedDate= if(isHoliday) DateUtil.getNextDayDate(result) else result
      if(sundayCheck(modifiedDate))
        modifiedDate=DateUtil.getNextDayDate(modifiedDate)
      if(holidayCheck(modifiedDate))
        modifiedDate=DateUtil.getNextDayDate(modifiedDate)   
        
      if (isHoliday) checkSIdDelday = (true, result, modifiedDate) else checkSIdDelday = (false, result, modifiedDate)
    } catch {
      case e: Exception => log.error("failed to check deldates", e)
    }
    checkSIdDelday
  }   
   /*
id: String, modal: ModalWindow, var masterList: List[OMDeldayValidationEntity],
                              ordDay:Date,delDay:Date, ms: RootWebpage, targetmain: AjaxRequestTarget,mso:OMFilterPanel,sqsEntity: OMFilterEntity,dsd:DSDOrdSelFilterEntity,isFromOM:Boolean,dsdP:DSDOrdFilterPanel*/

   def showDSDDelDayModal(target: AjaxRequestTarget, modal: MSModalWindow, delDay:Date ,flagDeldayChDelday:(Boolean,Date,Date)) {   
     try{
     target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");  
     var lst:ListBuffer[OMDeldayValidationEntity]= new ListBuffer[OMDeldayValidationEntity]() 
     lst.+=(OMDeldayValidationEntity(flagDeldayChDelday._2,flagDeldayChDelday._3))
     val modalpanel = new OMDeldayValidationPanel(modal.getContentId, modal, lst.toList,DateUtil.today,delDay,ms,target,null,null,filterEnty,false,this) 
     modal.setInitialHeight(315)
     modal.setInitialWidth(520)
     modal.setMinimalHeight(315)
     modal.setMinimalWidth(520)
     modal.setContent(modalpanel) 
     modal.setTitle("Deliveryday's Info:")
     modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    modal.setAutoSize(true)
    modal.show(target)
     }catch{
       case e:Exception=>log.error("failed to showDSDDelDayModal",e)
     }
   }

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

  /** onExecute called when F7 is pressed*/
  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    if (isFromOK)
      doOnExecute(target)
    else {
      var sbRes = ms.validate.isValidFilterCriteria(filterEnty)
      if (sbRes == null) doOnExecute(target)
      else { isFromOK = false; ms.showErrorMsg(sbRes.toString(), target) }
    }
  } //end of onExecute  

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    /** if F8 shall be limited to execute only when modal is shown ... */
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        if (ms.validate.isValidOrderNo(filterEnty.orderNo)) {
          getDsdGlue.setDsdOrdSelFiterEntity()
          doRespond(target)
        } else if (ms.rootPageParameters.get("srchClick").toString().equals("true")) {
          doRespond(target)
        } else {
          ms.showInfoMsg(ms.getKeyVal("incorrectSupName"), target)
        }
      } catch {
        case e:Exception => log.error("Unable to set the selected values in filter:" ,e)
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
    target.add(ms.feedbackPanel)
    target.add(getPage())
    modal.close(target)
  } //end of onAbort

  def doRespond(target: AjaxRequestTarget) = {
    log.debug("...called doRespond")
    var submitParameters: PageParameters = new PageParameters
    submitParameters.set("paramPUAR", filterEnty.puar.toInt)
    submitParameters.set("paramSL", filterEnty.sl.toInt)
    submitParameters.set("paramSid", filterEnty.sidWithName.split("-").head.toString().trim())
    //filterEnty.sidName_=(filterEnty.sidWithName.split("-").tail.mkString("-"))
    submitParameters.set("paramSidName", filterEnty.sidWithName.split("-").tail.mkString("-").trim())

    //submitParameters.set("paramOrdDay", if (filterEnty.ordDay == null) "" else dateFormat format filterEnty.ordDay toString)
    submitParameters.set("paramDelDay", if (filterEnty.delDay == null) "" else dateFormat format filterEnty.delDay toString)

    submitParameters.set("paramSupNo", if (filterEnty.supNo == null) "" else filterEnty.supNo)
    submitParameters.set("paramSupName", if (filterEnty.supName == null) "" else filterEnty.supName)
    submitParameters.set("paramOrdsLst", if (filterEnty.ordLst == null || filterEnty.ordLst.trim().equals("")) "" else filterEnty.ordLst)
    submitParameters.set("paramOrdNoInCondition", if (filterEnty.orderNo == null) "" else filterEnty.orderNo)
    submitParameters.set("paramArtNos", if (filterEnty.artNos == null) "" else filterEnty.artNos)
    submitParameters.set("paramSubsysNos", if (filterEnty.subsysNos == null) "" else filterEnty.subsysNos)
    submitParameters.set("paramArtDesc", if (filterEnty.artDesc == null) "" else filterEnty.artDesc)
    submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
    submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
    //To differentiate whether it is from main screen or from filter 
    submitParameters.set("isFromFilter", "true")
    log.info("submitparameter for DSD: " + submitParameters)
    /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
    // setResponsePage(classOf[DSDOrdScreen], submitParameters)
    ms.yellowPanel.isModalEnabled = false
    target.add(ms.getYellowPanel.modalpanel)
    val url = urlFor(classOf[DSDOrdScreen], submitParameters)
    target.appendJavaScript("window.location='" + url + "';")

  }

  def getDsdGlue = new DSDOrdGlue(filterEnty)

  override def onInitialize() {
    super.onInitialize()
    ms.tempFltrEnty = DSDOrdSelFilterEntity(prmSL.toInt, prmPuar.toInt, prmSid.toInt, prmSidName, prmsidsname, prmDelDay, prmSupNo, prmSupName, prmOrdNo, prmArtNos,prmSubsysNos, prmArtDesc, prmOrdsLst)
    ms.rootPageParameters.set("srchClick", "true")
  } //end of onInitialize

  /**
   * Start Form processing via Ajax ... .
   * be sure that all FormComponents are already added to the form!!!
   */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onkeyup");
} // end of DSDOrdFilterPanel  class 
