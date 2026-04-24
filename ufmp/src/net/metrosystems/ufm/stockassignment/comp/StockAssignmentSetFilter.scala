package net.metrosystems.ufm.stockassignment.comp

import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.basic._
import org.apache.wicket.markup.html.form._
import org.apache.wicket.model.Model
import org.apache.wicket.model.PropertyModel
import org.apache.wicket.model.ResourceModel
import org.apache.wicket.extensions.yui.calendar.DateField
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.markup.html.form.IChoiceRenderer
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import java.text.DateFormat
import java.util.Date
import java.util.Locale
import java.util.Calendar
import java.text.SimpleDateFormat
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.button.MSButton
import scala.collection.JavaConversions._
import collection.JavaConversions._
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.stockassignment.entity.StockAssignAssortEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignFilterEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignFilterGlue
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.stockassignment.entity.StockAssignSelectedEntity
import scala.collection.mutable.ListBuffer
import java.lang.{ Boolean => JBoolean }
import net.metrosystems.base.web.component.link.MSSubmitLink
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.session.RootSession
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.ufm.stockassignment.StockAssignValidation
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import scala.collection.immutable.TreeMap
import net.metrosystems.ufm.stockassignment.entity.StockAssignParamEntity
import net.metrosystems.base.util.UFMLogger
import StockAssignmentSetFilter.log 
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.ufm.stockassignment.entity.StockAssignAssortGlue

object StockAssignmentSetFilter {
	val log = UFMLogger.namedLog(classOf[StockAssignmentSetFilter].getCanonicalName())	
}

class StockAssignmentSetFilter(id: String, modal: MSModalWindow, inputParams: PageParameters, mainPage : StockAssignmentScreen) extends MSFilterPanel(id, modal) {
	
	val validate = new StockAssignValidation(mainPage)
	val rootSession = getSession().asInstanceOf[RootSession]
	/* Get the date format from the root session */
	val dateFormat = rootSession.dateFormat
	val dateFormatDb = RootApp.dateFormat
	val dcDBList = mainPage.dcDBList.sorted
	
  /* HashMaps are maintained to track the selected values */
  //To preserve the order of the keys TreeMap is used 	
  var assrtProdutMap = new TreeMap[String, Int]
  val delDCMap  = new HashMap[Date, Date]
  val cutoffMap = new HashMap[Date, Int]  
  val delDaySIDList = new ListBuffer[String] //String format of Dates
  val cutoffList    = new ListBuffer[String]
  val assortTypeMap = new HashMap[String, Int]
	var projDelDayDcMap = new HashMap[Int, List[StockAssignFilterEntity]]
  val proNameList = ListBuffer[String]()
  
  var projektID  = inputParams.getValues("pid").head.toString()
  var assortment = inputParams.getValues("asrt").head.toString()
  var puar       = inputParams.getValues("paramPUAR").head
 
  /* Get the list of available Assortments form the database */
  val assrtdbList: List[AssortmentEntity] = rootSession.userAssortments.filter(_.assortType==RootAppConstants.STAS)
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  
  val puarList: ListBuffer[String] = ListBuffer()
  setPuarList()
def setPuarList() = {
//      val z = mainPage.screenPuarList.get("mainmenu_stock_assignment").get.map(_.toInt)
//      val r = assrtdbList.map(assortment => assortment.puar.toString).distinct
    val puars = mainPage.screenPuarList.get("mainmenu_stock_assignment") match {
      case Some(x) =>assrtdbList.map(assortment => assortment.puar.toString).distinct.intersect(mainPage.screenPuarList.get("mainmenu_stock_assignment").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString)
    }
    puarList.appendAll(puars.distinct)
  }
  
   for (assortment <- assrtdbList) {
   puarList.foreach(ele=>{
    if  (ele.toInt == assortment.puar) assrtProdutMap += (assortment.puar + "-" + assortment.assrtName) -> assortment.projektID 
   })     
    assortTypeMap += (assortment.puar  + "-" + assortment.assrtName) -> assortment.assortType
  } //end of assortment list and PUAR list


  /*for (assortment <- assrtdbList) {
    assrtProdutMap += (assortment.puar + "-" + assortment.assrtName) -> assortment.projektID        
    assortTypeMap += (assortment.puar  + "-" + assortment.assrtName) -> assortment.assortType
  }//end of assortment list
  */
   
  log.debug("assortment:" + assortment)
  if (assortment != null && !assortment.equals("dummy")) {
    if (assrtProdutMap.containsKey(puar+ "-" + assortment)) {
      projektID = assrtProdutMap.apply(puar+"-"+assortment).toString()
    }
  } else {
    projektID = "1000000000"
  }
  
  /** Prepare the Assortment List */
  val assortList = assrtdbList.filter(elePuar => elePuar.puar == puar.toInt)
  if (assortList.size > 0) buildFreshAssortMap(assortList)
  
  /** Get the assortment for the selected puar */
  def buildFreshAssortMap(fdList: List[AssortmentEntity]) = {
    proNameList.clear
    fdList.map(ele => proNameList.append(ele.assrtName))
  }
  //end of buildFreshAssortMap 

  /* Read values from page parameters */
  var varorderDay            = dateFormat.parse(inputParams.get("od").toString)
  var strorderDay            = (RootApp.dateFormat format varorderDay).toString()
  var vardeliveryDaySID      = inputParams.get("ddsid").toString
  var varcutOffTime:String   = inputParams.get("cut").toString
  var varartWithQuant: java.lang.Boolean    = inputParams.get("awq").toBoolean
  var varstoresWithQuant: java.lang.Boolean = inputParams.get("swq").toBoolean
  var varquantityGap      = inputParams.get("qg").toString()
  val listQuantityGap     = List[String]("<0", ">0", "=0") //List quantityGap option list -- Get it from DB

  /* Additional filter criteria */
  var varSgNo     = inputParams.get("sgno").toString()
  var varArtNo    = inputParams.get("artno").toString()
  var varSubSysNo = inputParams.get("subsysno").toString()
  var varMerchGrp = inputParams.get("varMerchGrp").toString()
  var varArtDesc     = inputParams.get("artdesc").toString()
  var varRemStockCriteria = inputParams.get("remstkcriteria").toString()  
  var varSelDc = inputParams.get("dc").toString()
  
  val listRemStockCriteria = List[String]("<0", ">0", "=0") //List quantityGap option list -- Get it from DB  
  if(projektID == null || projektID.trim()== "") projektID="0"
  var filterDataList = getFilterData(strorderDay, projektID.toInt, varcutOffTime)

  /**
   *  Stock Assignment selected entity value object
   */
  var dspAssortment = if(assortment != null && !assortment.isEmpty()&& assortment.equals("*"))null else puar+"-"+assortment
  var sasEntity = new StockAssignSelectedEntity(projektID.toInt, dspAssortment, puar.toInt,
    varorderDay, vardeliveryDaySID, varcutOffTime,
    varartWithQuant, varstoresWithQuant, varquantityGap, varSgNo, varArtNo, varSubSysNo,varMerchGrp, varArtDesc, varRemStockCriteria, varSelDc)
  
  if (!assortList.isEmpty && (sasEntity.assrtName == null || sasEntity.assrtName.equals("*") || sasEntity.assrtName.trim.equals(""))) setInitialFilterData
  
  /**To set Initial filter data if assortment name in yellow panel is empty*/
  
  def setInitialFilterData() {
    sasEntity.assrtName_=(puar+"-"+assortList.head.assrtName); sasEntity.projektID_=(assortList.head.projektID)
    filterDataList = getFilterData(dateFormat format sasEntity.orderDay toString (), sasEntity.projektID)
    buildFreshMap(filterDataList)
    sasEntity.deliveryDaySID_=(if (delDaySIDList.size > 0) delDaySIDList.head else "")
  }
  
  buildFreshMap(filterDataList)

  /**
   * Create Form component and all other components
   * to the form
   */

  val form = new Form("form")
  form.setOutputMarkupId(true)

  add(form)
 
  var assrtcmp = new DropDownChoice("assrt-name", VarModel(sasEntity.assrtName, sasEntity.assrtName_=), new ListBuffer[String]().++=:(assrtProdutMap.keys.toList))
  assrtcmp.checkRequired()
  assrtcmp.setOutputMarkupId(true)
  f7FocusComp = assrtcmp
  form.add(assrtcmp)
  
  var dc = new DropDownChoice("dcNo", VarModel(sasEntity.selDC, sasEntity.selDC_=), dcDBList)
  dc.setNullValid(true)
  dc.setOutputMarkupId(true)
  form.add(dc)
  dc.add(new  AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget){
      
    }
  })
  
  val orderDay = new MSRichDateTextField("orderDay", VarModel(sasEntity.orderDay, sasEntity.orderDay_=))
  orderDay.setOutputMarkupId(true)
  orderDay.setRequired(true)
  form.add(orderDay)
  
  val deliveryDaySID = new DropDownChoice("deliveryDaySID", VarModel(sasEntity.deliveryDaySID, sasEntity.deliveryDaySID_=), delDaySIDList)
  deliveryDaySID.setOutputMarkupId(true)
  /* Commented the below line to avoid empty list item*/
  deliveryDaySID.setNullValid(true)  
  
  form.add(deliveryDaySID)
  
  val cutOffTime = new DropDownChoice("cutOffTime", VarModel(sasEntity.cutOffTime, sasEntity.cutOffTime_=), cutoffList)
  cutOffTime.setOutputMarkupId(true)
  /* Commented the below line to avoid empty list item*/
  cutOffTime.setNullValid(true)
  form.add(cutOffTime)
  
  val artWithQuant = new CheckBox("artWithQuant", VarModel(sasEntity.artWithQuant, sasEntity.artWithQuant_=))
  artWithQuant.setOutputMarkupId(true)
  form.add(artWithQuant)
  
  val storesWithQuant = new CheckBox("storesWithQuant", VarModel(sasEntity.storesWithQuant, sasEntity.storesWithQuant_=))
  storesWithQuant.setOutputMarkupId(true)
  form.add(storesWithQuant)
  
  val quantityGap = new DropDownChoice("quantityGap", VarModel(sasEntity.quantityGap, sasEntity.quantityGap_=), listQuantityGap)
  quantityGap.setOutputMarkupId(true)
  quantityGap.setNullValid(true)
  form.add(quantityGap)
  quantityGap.add(new  AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget){
      
    }
  })
  
  val sgNo = new MSRichGenTextField("sgNo", VarModel(sasEntity.sgNo, sasEntity.sgNo_=))
  sgNo.setOutputMarkupId(true)
  form.add(sgNo)
  
  val artNo = new MSRichGenTextField("artNo", VarModel(sasEntity.artNo, sasEntity.artNo_=))
  artNo.setOutputMarkupId(true)
  form.add(artNo)
  
  val subSysNo = new MSRichGenTextField("subsysNo", VarModel(sasEntity.subSysNo, sasEntity.subSysNo_=))
  subSysNo.setOutputMarkupId(true)
  form.add(subSysNo)
   
  val merchGrp = new MSRichGenTextField("merchGrp", VarModel(sasEntity.merchGrp, sasEntity.merchGrp_=))
  merchGrp.setOutputMarkupId(true)
  form.add(merchGrp)
  
  val artDesc = new MSRichGenTextField("artDesc", VarModel(sasEntity.artDesc, sasEntity.artDesc_=))
  artDesc.setOutputMarkupId(true)
  form.add(artDesc)
  
  val remStockCriteria = new DropDownChoice("remStockCriteria", VarModel(sasEntity.remStockCriteria, sasEntity.remStockCriteria_=), listRemStockCriteria)
  remStockCriteria.setOutputMarkupId(true)
  remStockCriteria.setNullValid(true)
  form.add(remStockCriteria)
  remStockCriteria.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })
  
  /**
   *  On change event on Assortment filed
   */
  assrtcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (assrtProdutMap.containsKey(sasEntity.assrtName)) {
        sasEntity.projektID = assrtProdutMap.apply(sasEntity.assrtName)
      }
      filterDataList = getFilterData(strorderDay, sasEntity.projektID)
      vardeliveryDaySID = ""
      varcutOffTime = ""
      buildFreshMap(filterDataList)
      target.add(deliveryDaySID)
      target.add(cutOffTime)
    }
  })  
  
  /**
   *  On change event on DeliveryDaySID input field
   */
  deliveryDaySID.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      varcutOffTime = ""
      buildFreshMap(filterDataList, Some(sasEntity.deliveryDaySID))
      target.add(cutOffTime)
    }
  })

  /**
   * On change event on OrderDay input field
   */
  orderDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      strorderDay = (RootApp.dateFormat format sasEntity.orderDay).toString()
      filterDataList = getFilterData(strorderDay, sasEntity.projektID)
      vardeliveryDaySID = ""
      varcutOffTime = ""
      buildFreshMap(filterDataList)
      target.add(deliveryDaySID)
      target.add(cutOffTime)      
    }
  })  
  
 
  /**
   * To check whether the given filter criteria is valid or not.
   */
  def isValidFilterCriteria(target: AjaxRequestTarget): Boolean = {
    var sbRes = new StringBuffer()
    var isValid = true
      
    /* Check the Assortment type is valid or not */
    sbRes = validate.isValidAssortment(sasEntity,assortTypeMap)
    if (sbRes.length > 0) {mainPage.showErrorMsg(sbRes.toString(), target); isValid = false } 
    
    isValid match {
      case true => {
        /* Check mandatory input values (orderDay, deliveryDay or cutoff time is missing) */
	    sbRes = validate.isMandatoryCriteriaExists(sasEntity)      
	    if (sbRes.length > 0) { mainPage.showErrorMsg(sbRes.toString(), target); isValid = false }
      }
      case false => /* Do nothing */
    }

    if (isValid) {
      /* Check for sgno, artno and subsysno valid input */
      sbRes = validate.isValidAdlFilterCriteria(sasEntity)
      if (sbRes.length > 0) { mainPage.showErrorMsg(sbRes.toString(), target); isValid = false }
    }    		
    
    isValid
  }//end of doValidate

  var isFromOK = false
  
  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target:AjaxRequestTarget, form: Form[_]) => {
           if(isValidFilterCriteria(target)) {
        isFromOK = true
    			onExecute(target)
    			/* To set the filterImage visibility in yellow panel */
    			mainPage.yellowPanel.showAdditionalFilterImg(false, target)
    	   } 
    },
    (target:AjaxRequestTarget, form: Form[_]) => {}) 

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
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");

  /**
   *  Get the delivery day dc and cutoff for the selected store delivery day
   */
  def buildFreshMap(filterDataList: List[StockAssignFilterEntity], delDayStr: Option[String] = None) = {
  	
  	projDelDayDcMap.clear() 	  	
  	if(filterDataList != null && filterDataList.size > 0) {projDelDayDcMap.put(filterDataList(0).projektID, filterDataList)} 
  	  	
    delDaySIDList.clear()
    cutoffList.clear()    
    for (le <- filterDataList.sortBy(_.deliveryDaySID)) {    	
    	val	dtDelDaySid = dateFormat.format(le.deliveryDaySID)
    	if(dtDelDaySid != null && !(dtDelDaySid.trim().equals(""))) {
    		val sidDelDay = dateFormat.format(le.deliveryDaySID)
    		if(!delDaySIDList.contains(sidDelDay)) delDaySIDList += sidDelDay
    	}
    	
    	if(delDayStr != None) {
    		if(DateUtil.isSameDay(le.deliveryDaySID, DateUtil.getDate(delDayStr.get))) {
    			val ct = le.cutOffTime+"" 
		      if (!cutoffList.isEmpty) {
			    	if (!cutoffList.contains(ct)) {
			    		if(ct < cutoffList.head ) cutoffList.prepend(ct)
			    		else cutoffList.append(ct)
			    	}
		      } else cutoffList.append(ct) 
    		}//end of same day check.
    	} else {    			
	    	val ct = le.cutOffTime+"" 
	      if (!cutoffList.isEmpty) {
		    	if (!cutoffList.contains(ct)) {
		    		if(ct < cutoffList.head ) cutoffList.prepend(ct)
		    		else cutoffList.append(ct)
		    	}
	      } else cutoffList.append(ct) 
    	}//end of delDayStr check.
    }//end of for loop     
    
    /* If cutoff time 2 exists, we should display 1+2 also, if user selects this 
     * the data will be shown in history mode, even the order day is today and export is not yet done */
    if(cutoffList.contains("2")) cutoffList.append("1+2")
      
    setInitialValues
  }//end of buildFreshMap
  
  /**
   * To set the initial values, if any while showing the dialog.
   */
  def setInitialValues(): Unit = {
  	/* Existence deliveryDay check */
  	if(vardeliveryDaySID != null && !(vardeliveryDaySID.trim().equals("")) 
  			              && delDaySIDList.contains(vardeliveryDaySID.trim())) {
  		sasEntity.deliveryDaySID = vardeliveryDaySID
  	} else if(delDaySIDList.size > 0) {
  		/* List of delivery days are available */
  		sasEntity.deliveryDaySID = delDaySIDList(0)
  	}
  	
  	/* Existence cutoff time check */
    if (cutoffList.size > 0) {
      /* List of cutoff times available, set 1 as default one */
      if (!cutoffList.contains("1")) cutoffList.prepend("1")
  	if(varcutOffTime != null && !(varcutOffTime.trim().equals("")) 
  			                     && cutoffList.contains(varcutOffTime.trim())) {
  		sasEntity.cutOffTime = varcutOffTime
      } else sasEntity.cutOffTime = "1"
  	}
  	
  	/* Check for remaining stock criteria  */
  	if(varRemStockCriteria != null && !(varcutOffTime.trim().equals(""))){
  		sasEntity.remStockCriteria = varRemStockCriteria
  	}  	
  }//end of setInitialValues

  /**
   *  Returns a list of stock assign entities
   */
  def getFilterData(orderday: String, intProduktid: Int, cutOffTime: String = "1+2"): List[StockAssignFilterEntity] = {
    new StockAssignFilterGlue().loadAll(RootAppConstants.STAS, DateUtil.toSqlDate(orderday), intProduktid, cutOffTime)
  }
  
  /**
   * To get the delivery day dc.
   */
  def getDeliveryDayDC(saSelEnty: StockAssignSelectedEntity): String = {
  	var result = ""  	
  	try { 
	  	var filterEntyOptionLi = projDelDayDcMap.get(saSelEnty.projektID)
	  	if(filterEntyOptionLi != None) {
	  		var filterEntyLi = filterEntyOptionLi.get
	  		
	  		var li = filterEntyLi.filter(ele => {ele.projektID == saSelEnty.projektID && 
	  			DateUtil.isSameDay(ele.orderDay, saSelEnty.orderDay) && 
	  			DateUtil.isSameDay(ele.deliveryDaySID, DateUtil.getDate(saSelEnty.deliveryDaySID))})	  			
	  	  if(li.size > 0) result = dateFormat format li(0).deliveryDayDC toString	  			
	  	}//end of none check.
  	} catch {
  		case _:Throwable  => { log.debug("Unable to get the delivery day dc") }
  	}
  	result	
  }//end of getDeliveryDayDC

  def onExecute = (target:AjaxRequestTarget) => {
    log.trace("called onExecute")
    if(isFromOK) 
    	doOnExecute(target)
    else if(isValidFilterCriteria(target)) 
    	doOnExecute(target)
    isFromOK = false
  }//end of onExecute
  
  def doOnExecute(target:AjaxRequestTarget) = {  	
    // if F8 shall be limited to execute only when modal is shown ...    
    if(modal.isShown()){
    	log.debug("called F8 with modal ...")
    	var assName = ""
	    try {
	      if(sasEntity.assrtName != null && sasEntity.assrtName.contains('-')) {	      	
	      	/* If the assrtName value contains hyphen - then this logic will work out, supports only one value
	      	 * @tobedone should be support for any number of hyphens in assrtName */
	      	var selPuar:Int = (sasEntity.assrtName.split('-').apply(0)).toInt
	      	sasEntity.puar = selPuar
	      	if(sasEntity.assrtName.count(_ == '-') > 1) assName = sasEntity.assrtName.replace((selPuar + "-"), "")	      		
	      	else assName = sasEntity.assrtName.split('-').apply(1)	      	
	      } else assName = sasEntity.assrtName   
	     
	      var submitParameters: PageParameters = new PageParameters
	      submitParameters.set("pid", sasEntity.projektID.toString())
	      //submitParameters.set("asrt", sasEntity.assrtName)
	      submitParameters.set("asrt", assName)
	      submitParameters.set("paramPUAR", sasEntity.puar.toString())
	      submitParameters.set("dc", if(sasEntity.selDC == null) "" else sasEntity.selDC.toString())
	      submitParameters.set("od", dateFormat format sasEntity.orderDay toString)
	      
	      /* To capture the delivery day dc */
	      submitParameters.set("deldaydc", getDeliveryDayDC(sasEntity))
	      
	        val isAutoExpAllowed = assrtdbList.groupBy(_.projektID).get(sasEntity.projektID) match {
          case Some(x) => x.head.isAutoExpAllowed
          case None    => false
        }
	      
	       submitParameters.set("isAutoExp", isAutoExpAllowed)
	      val pushThrough_WsEXP = new StockAssignAssortGlue().getIsAssortmentPushThroughAndWsExport(sasEntity.projektID)
	   /*      val pushThrough = assrtdbList.groupBy(_.projektID).get(sasEntity.projektID) match {
          case Some(x) => x.head.pushThrough
          case None    => false
        }*/
	      
	      submitParameters.set("pushthrough", pushThrough_WsEXP._1)
	      submitParameters.set("wsexport",pushThrough_WsEXP._2)
	      /* Filter criteria */
	      if (deliveryDaySID.getModelObject() == null) submitParameters.set("ddsid", "")	       
	      else submitParameters.set("ddsid", sasEntity.deliveryDaySID)	           
	      	      
	      submitParameters.set("cut", sasEntity.cutOffTime.toString())
	      submitParameters.set("awq", sasEntity.artWithQuant)
	      submitParameters.set("swq", sasEntity.storesWithQuant)
	      submitParameters.set("qg", sasEntity.quantityGap)
	      
	      /* Additional filter criteria */
	      submitParameters.set("sgno", sasEntity.sgNo)
	      submitParameters.set("artno", sasEntity.artNo)
	      submitParameters.set("subsysno", sasEntity.subSysNo)
      	submitParameters.set("varMerchGrp", sasEntity.merchGrp)
	      submitParameters.set("artdesc", sasEntity.artDesc)
	      submitParameters.set("remstkcriteria", sasEntity.remStockCriteria)
        submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
        submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
	      
	      /* To differentiate whether it is from main screen or from filter */
	      submitParameters.set("isFromfilter", "true")
	      
	      log.debug("submitparameter SAFP: " + submitParameters)
	      	      
        var sapEntry = StockAssignParamEntity(sasEntity.puar, sasEntity.projektID, assName, if (sasEntity.selDC == null) "" else sasEntity.selDC.toString())
        sapEntry.orderDay = sasEntity.orderDay; sapEntry.deliveryDaySID = sasEntity.deliveryDaySID
        sapEntry.artWithQuant = sasEntity.artWithQuant; sapEntry.storesWithQuant = sasEntity.storesWithQuant
        sapEntry.quantityGap = sasEntity.quantityGap; sapEntry.cutOffTime = sasEntity.cutOffTime
        //rootSession.selStasInfo = Some(sapEntry)
        rootSession.setAttribute("UserAssortment", sapEntry)
        /**
         * back to STAS feature 
         */
         rootSession.stockAssignmentSearchCriteria=submitParameters
         
         /* In order to address the QC:17076,22333,24706 - Disable modal window to prevent multiple clicks*/
          //setResponsePage(classOf[StockAssignmentScreen], submitParameters)   
         mainPage.yellowPanel.isModalEnabled = false
         target.add(mainPage.getYellowPanel.modalpanel)
         val url = urlFor(classOf[StockAssignmentScreen], submitParameters)
         target.appendJavaScript("window.location='" + url + "';")
	        
	    } catch {
	      case e: Throwable => log.error("Unable to set the selected values in filter:" ,e)
	    }
    }else{
      log.debug("called F8, but no modal.shown ...")
    }    
  }
  
  /**
   * Will respond for dialog abort. 
   */
  def onAbort = (target:AjaxRequestTarget) => {
	  log.trace("...called onAbort")
	  target.add(getPage())	  
	  modal.close(target)
  }
} 