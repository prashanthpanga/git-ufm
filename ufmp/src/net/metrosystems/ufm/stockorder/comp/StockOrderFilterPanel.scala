package net.metrosystems.ufm.stockorder.comp

import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.{bufferAsJavaList, mutableMapAsJavaMap, seqAsJavaList}
import scala.collection.mutable.{ArrayBuffer, HashMap, ListBuffer}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.{AjaxFormComponentUpdatingBehavior, AjaxFormValidatingBehavior}
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.{CheckBox, DropDownChoice, Form, ListMultipleChoice}
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.{MSRichDateTextField, MSRichGenTextField}
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.stockorder.{StockOrderScreen, StockOrderValidation}
import net.metrosystems.ufm.stockorder.entity.{StkOrdSelectedFilterEntity, WeekDays}
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.ufm.stockorder.entity.StkOrdDCDeldayHolidayEntity
import net.metrosystems.base.util.DateUtil
import com.google.gson.Gson
import java.util.ArrayList
import scala.collection.JavaConverters._
import org.apache.wicket.AttributeModifier
import org.apache.wicket.model.Model
import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
import net.metrosystems.base.web.RootAppConstants


class StockOrderFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, mainPage: StockOrderScreen) extends MSFilterPanel(id, modal) {

 
  val validate = new StockOrderValidation(mainPage)
  /* Get the date format from the root session */
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat
  val dateFormatDb = RootApp.dateFormat
  val rootSession = getSession().asInstanceOf[RootSession]
   lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()
  
  /* Get country code */
  val country = getSession().asInstanceOf[RootSession].getLocale().getCountry()
  
  /* HashMaps are maintained to track the selected values */
  val assrtProdutMap = new HashMap[String, Int]
  val assrtPuarMap = new HashMap[String, Int]
  val delDCMap = new HashMap[Date, Date]
  val cutoffMap = new HashMap[Date, Int]
  val assrtNameList = new ListBuffer[String]
  val dcDBList = new ListBuffer[String]
  val delDaySIDList = new ListBuffer[String] //String format of Dates
  val cutoffList = new ListBuffer[String]
  val assortTypeMap = new HashMap[String, Int]
  val puarList = new ListBuffer[Int]
  var dcSatSunHoliMap = new HashMap[Int,(Int,Int,Int)]
  var sortDCDBList = new ListBuffer[String]
  var projektID = 0
   val realholidays=RootApp.holidayList

 
  var selectedVals = ArrayBuffer[String]()

  val dcMD = RootApp.proxyMD.getDCInfoMap()
  
  dcMD.foreach(eleDC => {
    dcDBList.append(eleDC._2.dcNr.toString())
  })
  
  if(!dcDBList.isEmpty){
  dcSatSunHoliMap =RootApp.dcHolidayFlagMap(dcDBList.mkString(",")) 
  }
  /*
   * Sorting the DC's list
   */
  if (dcDBList.size > 0) sortDCDBList = dcDBList.sortWith((a,b)=>a .compareTo(b)<0)
  
  /* Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

 /* Prepare the PUAR List */
//   assrtdbList.map(a => puarList.append(a.puar) )
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("mainmenu_stock_order").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = mainPage.screenPuarList.get("mainmenu_stock_order") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(mainPage.screenPuarList.get("mainmenu_stock_order").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }  
   

 /*
  * Get the all the puar and assortments 
  */
  for (assortment <- assrtdbList) {
    assrtProdutMap += (assortment.puar + "-" + assortment.assrtName) -> assortment.projektID
   } //end of assortment list 

  
  /* Read values from page parameters */
  var paramPUAR = inputParams.get("paramPUAR").toString()
  var paramAssortment = inputParams.get("paramAssortment").toString()

  val tempDelDayFrom = inputParams.get("paramDelDayFrom").toString()
  var paramDelDayFrom = if (tempDelDayFrom != null && !tempDelDayFrom.equals("") )
    dateFormat.parse(tempDelDayFrom)
  else null

  val tempDelDayUntil = inputParams.get("paramDelDayUntil").toString()

  var paramDelDayUntil = if (!tempDelDayUntil.equals("") && tempDelDayUntil != null)
    dateFormat.parse(tempDelDayUntil)
  else null
  
  var paramDC = inputParams.get("paramDC").toString()

  val listvalsAsString = inputParams.get("paramDcList").toString()
  if (listvalsAsString != null && listvalsAsString.length() > 0) {
    selectedVals.clear()
    listvalsAsString.split(",").foreach((s:String) => selectedVals.add( s.trim ))
  } else {
    selectedVals.clear()
  }

  var paramSupplierNr = inputParams.get("paramSupplierNr").toString()
  val paramSupplierName = inputParams.get("paramSupplierName").toString()

 /*
  * get day of the week
  */
  var paramCheckAll: java.lang.Boolean = inputParams.get("paramCheckAll").toBoolean
  var paramMon: java.lang.Boolean = inputParams.get("paramMon").toBoolean
  var paramTue: java.lang.Boolean = inputParams.get("paramTue").toBoolean
  var paramWed: java.lang.Boolean = inputParams.get("paramWed").toBoolean
  var paramThu: java.lang.Boolean = inputParams.get("paramThu").toBoolean
  var paramFri: java.lang.Boolean = inputParams.get("paramFri").toBoolean
  var paramSat: java.lang.Boolean = inputParams.get("paramSat").toBoolean
  var paramSun: java.lang.Boolean = inputParams.get("paramSun").toBoolean
  
  /* Additional filter criteria */
  var paramSgNr = inputParams.get("paramSgNr").toString()
  var paramArtNr = inputParams.get("paramArtNr").toString()
  var paramSubsysNr = inputParams.get("paramSubsysNr").toString()
  var paramArtDesc = inputParams.get("paramArtDesc").toString()
  val paramMerchGrp =  inputParams.get("paramMerchGrp").toString()
  var paramRemstkcriteria = inputParams.get("paramRemstkcriteria").toString()
  val listRemStockCriteria = List[String]("<=0", "<0", "=0", ">0", ">=0") //List quantityGap option list -- Get it from DB    

 /**
  *  Stock Order selected entity value object
  */
  var days   =  WeekDays (paramMon,paramTue,paramWed,paramThu,paramFri,paramSat,paramSun)
  var sosEnt =  StkOrdSelectedFilterEntity(paramPUAR.toInt, projektID, paramAssortment, paramDC, paramSupplierNr, paramSupplierName, paramSgNr, paramArtNr, paramSubsysNr, paramArtDesc,paramMerchGrp, paramRemstkcriteria, null, paramDelDayFrom, paramDelDayUntil, selectedVals,paramCheckAll,days)

 /*
  * Refreshing the assortment list based on the puar value.
  */
  val assortList = assrtdbList.filter(elePuar => elePuar.puar == paramPUAR.toInt)
  if (assortList.size > 0) buildFreshMap(assortList)

 /**
  * Create Form component and all other components
  * to the form
  */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  var purArea = new DropDownChoice("puar", VarModel(sosEnt.puar, sosEnt.puar_=), puarList.distinct)
  purArea.setOutputMarkupId(true)
  purArea.setNullValid(false)
  f7FocusComp = purArea
  form.add(purArea)

  var assortment = new DropDownChoice("assrt-name", VarModel(sosEnt.assrtName, sosEnt.assrtName_=), assrtNameList)
  assortment.setOutputMarkupId(true)
  assortment.setNullValid(true)
  form.add(assortment)
  assortment.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })

 /*
  * Setting the default value on load.
  */
  if(sosEnt.dcList.isEmpty){
    val defaultValue = ArrayBuffer[String]()
    if(sortDCDBList.size>0) {
    defaultValue.append(sortDCDBList.get(0))
      sosEnt.dcList_=(defaultValue)
    }
  }

 /*
  * setting the selected values to the model 
  */
  val dcList = new ListMultipleChoice[String]("dcList", VarModel.forList(sosEnt.dcList), sortDCDBList)
  dcList.setOutputMarkupId(true)
  dcList.setMaxRows(4)
  form.add(dcList)
 
  val suppNr = new MSRichGenTextField("suppNr", VarModel(sosEnt.suppNr, sosEnt.suppNr_=))
  suppNr.setOutputMarkupId(true)
  form.add(suppNr)

  val suppName = new MSRichGenTextField("suppName", VarModel(sosEnt.suppName, sosEnt.suppName_=))
  suppName.setOutputMarkupId(true)
  form.add(suppName)

  val ordDay = new MSRichDateTextField("orderDay", VarModel(sosEnt.ordDay, sosEnt.ordDay_=))
  ordDay.setOutputMarkupId(true)
  ordDay.setVisible(false)
  form.add(ordDay)

  val delDayFrom = new MSRichDateTextField("delDayFrom", VarModel(sosEnt.DelDayFrom, sosEnt.DelDayFrom_=))
  delDayFrom.setOutputMarkupId(true)
  form.add(delDayFrom)
  
    delDayFrom.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (sosEnt.DelDayUntil != null && sosEnt.DelDayFrom != null) {
        if (sosEnt.DelDayUntil.getTime < sosEnt.DelDayFrom.getTime ) {
          sosEnt.DelDayUntil = sosEnt.DelDayFrom
          target.add(delDayUntil)
        }
      }
    }
    

  })

  val delDayUntil = new MSRichDateTextField("delDayUntil", VarModel(sosEnt.DelDayUntil, sosEnt.DelDayUntil_=))
  delDayUntil.setOutputMarkupId(true)
  form.add(delDayUntil)
  
  var modals = new MSModalWindow("modals")
 
  form.add(modals)
  
  delDayUntil.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (sosEnt.DelDayUntil != null && sosEnt.DelDayFrom != null) {
        if (sosEnt.DelDayUntil.getTime < sosEnt.DelDayFrom.getTime) {
          sosEnt.DelDayFrom = sosEnt.DelDayUntil
          
          target.add(delDayFrom)
          
        }
      }
    }
  })
  
  
  def getStockOrderDCDeldayList(dcList:ArrayBuffer[String],deldayList:ListBuffer[Date])={
    
    val  StkOrdDCDeldayHolidayList:ArrayBuffer[StkOrdDCDeldayHolidayEntity]= for {
    dcNo <- dcList
    delday <- deldayList
} yield StkOrdDCDeldayHolidayEntity(dcNo.toInt,DateUtil.getDisplayDate(delday),"false")
    
    StkOrdDCDeldayHolidayList.toList
    
  }
  
  def saturdayCheck(date:Date,dcNo:Int):Boolean={   
    if(DateUtil.isSaturday(date)){
       val satSunHoli=  dcSatSunHoliMap.get(dcNo).getOrElse(0,0,0)
         if(satSunHoli._1==0) false else true       
     } 
     else
       false
  }
  
  def sundayCheck(date:Date,dcNo:Int):Boolean={   
    if(DateUtil.isSunday(date)){    
       val satSunHoli=  dcSatSunHoliMap.get(dcNo).getOrElse(0,0,0)
         if(satSunHoli._2==0) false else true      
       }
    else false      
  }
  
  def holidayCheck(date:Date,dcNo:Int):Boolean={    
    if(realholidays.contains(date)){
      val satSunHoli=  dcSatSunHoliMap.get(dcNo).getOrElse(0,0,0)
         if(satSunHoli._3==0) false else true  
    }  else false
             
  }
  
  
  def getDatesInBetweenDatesDcNo(startDate:Date,endDate:Date,dcList:ArrayBuffer[String]):(ListBuffer[Date],List[StkOrdDCDeldayHolidayEntity])={  
   val count= DateUtil.daysBetween(startDate, endDate)
  var list: ListBuffer[Date]=new ListBuffer[Date]()
   var i:Int=0
   var tempDate:Date=startDate
     var  StkOrdDCDeldayHolidayList:ListBuffer[StkOrdDCDeldayHolidayEntity]= new ListBuffer[StkOrdDCDeldayHolidayEntity]()
   try{
   var dcNos=dcList.map(_.toInt)
   dcNos.foreach { dcNo => { 
   while(count>=i){   
    if(  saturdayCheck(tempDate,dcNo)||sundayCheck(tempDate,dcNo)||holidayCheck(tempDate,dcNo)){
      list.+=(tempDate)
      StkOrdDCDeldayHolidayList.+=(StkOrdDCDeldayHolidayEntity(dcNo,DateUtil.getDisplayDate(tempDate),"false"))
    }
    tempDate=DateUtil.getNextDayDate(tempDate)
     i+=1
   }
   i=0
   tempDate=startDate
   }  
  }
   }
   catch{
     case ex:Exception=>log.error("error in executing getDatesInBetweenDatesDcNo",ex)
   }
   (list,StkOrdDCDeldayHolidayList.toList) 
  }
  val sgNo = new MSRichGenTextField("sgNr", VarModel(sosEnt.sgNr, sosEnt.sgNr_=))
  sgNo.setOutputMarkupId(true)
  form.add(sgNo)

  val artNo = new MSRichGenTextField("artNr", VarModel(sosEnt.artNr, sosEnt.artNr_=))
  artNo.setOutputMarkupId(true)
  form.add(artNo)

  val subSysNo = new MSRichGenTextField("subsysNr", VarModel(sosEnt.subSysNr, sosEnt.subSysNr_=))
  subSysNo.setOutputMarkupId(true)
  form.add(subSysNo)

  val artDesc = new MSRichGenTextField("artDesc", VarModel(sosEnt.artDesc, sosEnt.artDesc_=))
  artDesc.setOutputMarkupId(true)
  form.add(artDesc)
  
  val merchGrp = new MSRichGenTextField("merchGrp", VarModel(sosEnt.merGroupId, sosEnt.merGroupId_=))
  merchGrp.setOutputMarkupId(true)
  form.add(merchGrp)
  

  val remStockCriteria = new DropDownChoice("remStockCriteria", VarModel(sosEnt.remStkCriteria, sosEnt.remStkCriteria_=), listRemStockCriteria)
  remStockCriteria.setOutputMarkupId(true)
  remStockCriteria.setNullValid(true)
  form.add(remStockCriteria)
  remStockCriteria.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })
   
  
  def showSaveFilterModal(target: AjaxRequestTarget, modal: MSModalWindow, sqsEntity: StkOrdSelectedFilterEntity,submitParameters:PageParameters) {
   target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
     val holidays=getDatesInBetweenDatesDcNo(sqsEntity.DelDayFrom, sqsEntity.DelDayUntil,sqsEntity.dcList)._1
     var  StkOrdDCDeldayHolidayList=getDatesInBetweenDatesDcNo(sqsEntity.DelDayFrom, sqsEntity.DelDayUntil,sqsEntity.dcList)._2    
    mainPage.rootSession.setUserStockOrderDCDeldayHolidayEntity(StkOrdDCDeldayHolidayList) 
    log.info(mainPage.getLoggedInUserID())
    log.info(rootSession.userjsonMap.get(mainPage.getLoggedInUserID()))
       if(rootSession.userjsonMap.get(mainPage.getLoggedInUserID())!=null){
         StkOrdDCDeldayHolidayList= mainPage.rootSession.convertToObjectStockOrderDCDeldayHolidayEntity()
    } 
    val modalpanel = new StockOrderDCDeldayHolidayPanel(modal.getContentId, modal, StkOrdDCDeldayHolidayList,sqsEntity, mainPage,submitParameters,target)
     modal.setInitialHeight(255)
     modal.setInitialWidth(400)
     modal.setMinimalHeight(255)
     modal.setMinimalWidth(400)
    modal.setContent(modalpanel) 
    modal.setTitle(mainPage.getKeyVal("stockOrderTitle"))
    modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    modal.setAutoSize(true)
    modal.show(target)
  } //end of showSaveFilterModal
  
/*    This is currently not required.
  val checkAll = new AjaxCheckBox("checkAll", VarModel(sosEnt.checkAll,sosEnt.checkAll_=)){
      override protected def onUpdate(target: AjaxRequestTarget) = { }      
      add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
             if(getModelValue().toBoolean) {
               sosEnt.checkAll_=(false)
               sosEnt.dayEnt.mon_=(false)
               sosEnt.dayEnt.tue_=(false)
               sosEnt.dayEnt.wed_=(false)
               sosEnt.dayEnt.thu_=(false)
               sosEnt.dayEnt.fri_=(false)
               sosEnt.dayEnt.sat_=(false)
               sosEnt.dayEnt.sun_=(false)
             }else{
               sosEnt.checkAll_=(true)
               sosEnt.dayEnt.mon_=(true)
               sosEnt.dayEnt.tue_=(true)
               sosEnt.dayEnt.wed_=(true)
               sosEnt.dayEnt.thu_=(true)
               sosEnt.dayEnt.fri_=(true)
               sosEnt.dayEnt.sat_=(true)
               sosEnt.dayEnt.sun_=(true)
             }
              target.add(dayWMC)
                  log.debug("Check all value:"+getModelValue().toBoolean)
        }
      })      
  }
  checkAll.setOutputMarkupId(true)
  checkAll.setVisible(false)
  form.add(checkAll)
  */
  
  val dayWMC = new WebMarkupContainer("daywmc")
  dayWMC.setOutputMarkupId(true)
  form.add(dayWMC)
  
  val dayWMCSALE= new WebMarkupContainer("daywmcsale")
  dayWMCSALE.setOutputMarkupId(true)
  form.add(dayWMCSALE)

  val dayMon = new CheckBox("mon", VarModel(sosEnt.dayEnt.mon,sosEnt.dayEnt.mon_=))
  dayMon.setOutputMarkupId(true)
  dayWMC.add(dayMon)
  
  
  val dayTue = new CheckBox("tue", VarModel(sosEnt.dayEnt.tue,sosEnt.dayEnt.tue_=))
  dayTue.setOutputMarkupId(true)
  dayWMC.add(dayTue)
  
  val dayWed = new CheckBox("wed", VarModel(sosEnt.dayEnt.wed,sosEnt.dayEnt.wed_=))
  dayWed.setOutputMarkupId(true)
  dayWMC.add(dayWed)
  
  val dayThu = new CheckBox("thu", VarModel(sosEnt.dayEnt.thu,sosEnt.dayEnt.thu_=))
  dayThu.setOutputMarkupId(true)
  dayWMC.add(dayThu)
  
  val dayFri = new CheckBox("fri", VarModel(sosEnt.dayEnt.fri,sosEnt.dayEnt.fri_=))
  dayFri.setOutputMarkupId(true)
  dayWMC.add(dayFri)
  
  val daySat = new CheckBox("sat", VarModel(sosEnt.dayEnt.sat,sosEnt.dayEnt.sat_=))
  daySat.setOutputMarkupId(true)
  dayWMC.add(daySat)
  
  val daySun = new CheckBox("sun", VarModel(sosEnt.dayEnt.sun,sosEnt.dayEnt.sun_=))
  daySun.setOutputMarkupId(true)
  dayWMC.add(daySun)
  
  val previousSalesInfo = new CheckBox("SalesInfo", VarModel(sosEnt.HistSaleInfo,sosEnt.HistSaleInfo_=))
  previousSalesInfo.setOutputMarkupId(true)
  dayWMCSALE.add(previousSalesInfo)
  
 /**
  *  On change event on Assortment filed
  */
  purArea.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      val assortList = assrtdbList.filter(elePuar => elePuar.puar == sosEnt.puar)
      buildFreshMap(assortList)
      target.add(assortment)
    }
  })
  
 /**
  * To check whether the given filter criteria is valid or not.
  */
  def isValidFilterCriteria(target: AjaxRequestTarget): Boolean = {
    var sbRes = new StringBuffer()
    
    /* Check Whether PUAR is valid or not */
    sbRes = validate.isValidPuarCriteria(sosEnt)
    if (sbRes != null) { mainPage.showErrorMsg(sbRes.toString(), target); return false }

    /* Check for sgno, artno and subsysno valid input */
    sbRes = validate.isValidAdlFilterCriteria(sosEnt)
    if (sbRes.length > 0) { mainPage.showErrorMsg(sbRes.toString(), target); return false }

    /* Check the Supplier search is valid or not */
    sbRes = validate.isValidSuppCriteria(sosEnt)
    if (sbRes.length > 0) { mainPage.showErrorMsg(sbRes.toString(), target); return false }

    /* Check the Delivery Day From  search is valid or not */
    sbRes = validate.isValidDelDayFrom(sosEnt)
    if (sbRes.length > 0) { mainPage.showErrorMsg(sbRes.toString(), target); return false }

    /* Check the Delivery Day Until  search is valid or not */
    sbRes = validate.isValidDelDayUntil(sosEnt)
    if (sbRes.length > 0) { mainPage.showErrorMsg(sbRes.toString(), target); return false }

    if (sbRes.length == 0) return true else false
  } //end of doValidate

  
  var isFromOK = false
 
  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      if (isValidFilterCriteria(target)) {
      isFromOK = true

       onExecute(target)

        /* To set the filterImage visibility in yellow panel */
        //          mainPage.yellowPanel.showAdditionalFilterImg(false, target)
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

 /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onkeyup");

 /**
  *  Get the assortment for the selected puar
  */
  def buildFreshMap(filterDataList: List[AssortmentEntity]) = {
    assrtNameList.clear()
    for (le <- filterDataList) {
      assrtNameList += le.assrtName
    } //end of for loop     
  } //end of buildFreshMap

 /**
  * To set the initial values, if any while showing the dialog.
  */
  def setInitialValues(): Unit = {
  } //end of setInitialValues

  
  
  
 def onExecute = (target:AjaxRequestTarget) => {
    log.trace("called onExecute")
    if(isFromOK) 
      doOnExecute(target)
    else if(isValidFilterCriteria(target)) 
      doOnExecute(target)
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
        if (sosEnt.dcList.size() > 0) {
              sosEnt.dcNr =   sosEnt.dcList.mkString(",")
                submitParameters.set("paramDC",sosEnt.dcNr )
         } else submitParameters.set("paramDC", dcDBList.mkString(","))
        

        if (sosEnt.dcList.size() > 0) {
//           submitParameters.set("paramDcList", sosEnt.dcList )
//           ==> [ val1, val2, val3]
          submitParameters.set("paramDcList", sosEnt.dcList.mkString(",") )
//           ==>  val1, val2, val3
        } else submitParameters.set("paramDcList", "")

        submitParameters.set("paramPUAR", sosEnt.puar.toInt)

        if (sosEnt.assrtName != null && !(sosEnt.assrtName.equals("")))
          submitParameters.set("paramAssortment", sosEnt.assrtName)
        else submitParameters.set("paramAssortment", "")

        if (sosEnt.suppNr != null && !(sosEnt.suppNr.equals("")))
          submitParameters.set("paramSupplierNr", sosEnt.suppNr)
        else submitParameters.set("paramSupplierNr", "")

        if (sosEnt.suppName != null && !(sosEnt.suppName.equals("")))
          submitParameters.set("paramSupplierName", sosEnt.suppName)
        else submitParameters.set("paramSupplierName", "")

        if (delDayFrom.getModelObject() == null) submitParameters.set("paramDelDayFrom", "")
        else submitParameters.set("paramDelDayFrom", dateFormat format (sosEnt.DelDayFrom))

        if (delDayUntil.getModelObject() == null) submitParameters.set("paramDelDayUntil", "")
        else submitParameters.set("paramDelDayUntil", dateFormat format (sosEnt.DelDayUntil))

        if (assrtProdutMap.containsKey(sosEnt.puar + "-" + sosEnt.assrtName)) {
          sosEnt.projektID = assrtProdutMap.apply(sosEnt.puar + "-" + sosEnt.assrtName)
          submitParameters.set("paramProjectId", sosEnt.projektID)
        } else {
          sosEnt.projektID = 0
          submitParameters.set("paramProjectId", sosEnt.projektID)
        }

       /*
        * set day of the week
        */
        submitParameters.set("paramCheckAll", sosEnt.checkAll)
        submitParameters.set("paramMon", sosEnt.dayEnt.mon)
        submitParameters.set("paramTue", sosEnt.dayEnt.tue)
        submitParameters.set("paramWed", sosEnt.dayEnt.wed)
        submitParameters.set("paramThu", sosEnt.dayEnt.thu)
        submitParameters.set("paramFri", sosEnt.dayEnt.fri)
        submitParameters.set("paramSat", sosEnt.dayEnt.sat)
        submitParameters.set("paramSun", sosEnt.dayEnt.sun)
        submitParameters.set("paramHistSaleInfo", sosEnt.HistSaleInfo)
        
        /* Additional filter criteria */
        submitParameters.set("paramSgNr", sosEnt.sgNr)
        submitParameters.set("paramArtNr", sosEnt.artNr)
        submitParameters.set("paramSubsysNr", sosEnt.subSysNr)
        submitParameters.set("paramArtDesc", sosEnt.artDesc)
        submitParameters.set("paramMerchGrp", sosEnt.merGroupId)
        submitParameters.set("paramRemstkcriteria", sosEnt.remStkCriteria)  
        submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
        submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
        /* The Order day is set to current date */
      val paramOrderDay = dateFormat format new Date(System.currentTimeMillis())        
        submitParameters.set("paramOrderDay", paramOrderDay)
        
        /* set country code  */
        submitParameters.set("paramCountry", country)
         
        /* To differentiate whether it is from main screen or from filter */
        submitParameters.set("isFromfilter", "true")
        log.debug("submitparameter SAFP: " + submitParameters)
        val holidays=getDatesInBetweenDatesDcNo(sosEnt.DelDayFrom, sosEnt.DelDayUntil,sosEnt.dcList)._1
       if( holidays.isEmpty){          
        
        
         mainPage.rootSession.setUserStockOrderDCDeldayHolidayEntity(Nil)
        /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
        // setResponsePage(classOf[StockOrderScreen], submitParameters)  
        mainPage.session.capture.remove("isFromSTASParamArtNr")
        mainPage.session.capture.remove("isFromSTASParamSubsysNr")
        mainPage.yellowPanel.isModalEnabled = false      
        target.add(mainPage.getYellowPanel.modalpanel)
        val url = urlFor(classOf[StockOrderScreen], submitParameters)
        target.appendJavaScript("window.location='" + url + "';")        
        }
        else{
    showSaveFilterModal(target, modals, sosEnt,submitParameters)
        }
      } catch {
        case e: Throwable => log.error("Unable to set the selected values in filter:" ,e)
      }
    } else {
      log.debug("called F8, but no modal.shown ...")
    }
  }

 /**
  * Will respond for dialog abort.
  */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  }
  
} // end of StockOrderFilterPanel  class 
