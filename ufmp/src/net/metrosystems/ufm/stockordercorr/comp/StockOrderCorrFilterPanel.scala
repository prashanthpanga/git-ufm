package net.metrosystems.ufm.stockordercorr.comp

import java.util.Date

import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.mutable.ArrayBuffer
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.form.ListMultipleChoice
import org.apache.wicket.request.mapper.parameter.PageParameters

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.stockordercorr.StockOrderCorrScreen
import net.metrosystems.ufm.stockordercorr.StockOrderCorrValidation
import net.metrosystems.ufm.stockordercorr.entity.StkOrdCorrSelectedFilterEntity


class StockOrderCorrFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, mainPage: StockOrderCorrScreen) extends MSFilterPanel(id, modal) {

  val validate = new StockOrderCorrValidation(mainPage)
  /* Get the date format from the root session */
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat
  val dateFormatDb = RootApp.dateFormat
  val rootSession = getSession().asInstanceOf[RootSession]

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
  var sortDCDBList = new ListBuffer[String]
  var projektID = 0

  var selectedVals = ArrayBuffer[String]()

  val dcMD = RootApp.proxyMD.getDCInfoMap()
  
  dcMD.foreach(eleDC => {
    dcDBList.append(eleDC._2.dcNr.toString())
  })
  
  /*
   * Sorting the DC's list
   */
  if (dcDBList.size > 0) sortDCDBList = dcDBList.sortWith((a,b)=>a .compareTo(b)<0)
  
  /* Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

 /* Prepare the PUAR List */
  /*for (pa <- assrtdbList) {
    puarList.append(pa.puar.toInt)
  } */
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("mainmenu_stock_order_corr").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = mainPage.screenPuarList.get("mainmenu_stock_order_corr") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(mainPage.screenPuarList.get("mainmenu_stock_order_corr").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }
  //end of PUAR list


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
  var paramDelDayFrom = if (!tempDelDayFrom.equals("") && tempDelDayFrom != null)
    dateFormat.parse(tempDelDayFrom)
  else null

  val tempDelDayUntil = inputParams.get("paramDelDayUntil").toString()

  var paramDelDayUntil = if (!tempDelDayUntil.equals("") && tempDelDayUntil != null)
    dateFormat.parse(tempDelDayUntil)
  else null
  
  
    val tempOrdDay = inputParams.get("paramOrdDay").toString()

  var paramOrderDay = if (!tempOrdDay.equals("") && tempOrdDay != null)
    dateFormat.parse(tempOrdDay)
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

 
  
  /* Additional filter criteria */
  
  var paramSgNr = inputParams.get("paramSgNr").toString()
  var paramArtNr = inputParams.get("paramArtNr").toString()
  var paramSubsysNr = inputParams.get("paramSubsysNr").toString()
  var paramArtDesc = inputParams.get("paramArtDesc").toString()
//  var paramRemstkcriteria = inputParams.get("paramRemstkcriteria").toString()
  //val listRemStockCriteria = List[String]("<0", ">0", "=0") //List quantityGap option list -- Get it from DB  
  var paramOrdNr = inputParams.get("paramOrdNr").toString()
  
 /**
  *  Stock Order selected entity value object
  */
  var sosEnt =  StkOrdCorrSelectedFilterEntity(paramPUAR.toInt, projektID, paramAssortment,  paramDC,paramSupplierNr
        		 							  ,paramSupplierName,paramSgNr,paramArtNr,paramSubsysNr,paramArtDesc,null,
        		 							  paramOrdNr,paramOrderDay,paramDelDayFrom,paramDelDayUntil,selectedVals )            
  
  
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
  form.add(ordDay)
  ordDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })

  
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
  
  
  
  
  
  
  
  
  
  
  val orderNr = new MSRichGenTextField("orderNr", VarModel(sosEnt.ordNr, sosEnt.ordNr_=))
  orderNr.setOutputMarkupId(true)
  form.add(orderNr)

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
  
  /*
  val remStockCriteria = new DropDownChoice("remStockCriteria", VarModel(sosEnt.remStkCriteria, sosEnt.remStkCriteria_=), listRemStockCriteria)
  remStockCriteria.setOutputMarkupId(true)
  remStockCriteria.setNullValid(true)
  form.add(remStockCriteria)
  remStockCriteria.setVisibilityAllowed(false)
 */ 
  


   /**
  *  On change event on PUAR filed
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
    if (sbRes.length > 0) {  mainPage.showErrorMsg(sbRes.toString(), target); return false }

    /* Check the Order Day   search is valid or not */
    sbRes = validate.isValidOrdDay(sosEnt)
    if (sbRes.length > 0) {  mainPage.showErrorMsg(sbRes.toString(), target); return false }
    
    
    if (sbRes.length == 0) return true else false
  } //end of doValidate

 
  var isFromOK = false
  
  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target:AjaxRequestTarget, form: Form[_]) => {
           if(isValidFilterCriteria(target)) {
        	   	isFromOK = true
    			onExecute(target)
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

        if (ordDay.getModelObject() == null) submitParameters.set("paramOrdDay", "")
        else submitParameters.set("paramOrdDay", dateFormat format (sosEnt.ordDay))
        
        
        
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

        /* Additional filter criteria */
        submitParameters.set("paramSgNr", sosEnt.sgNr)
        submitParameters.set("paramArtNr", sosEnt.artNr)
        submitParameters.set("paramSubsysNr", sosEnt.subSysNr)
        submitParameters.set("paramArtDesc", sosEnt.artDesc)
//        submitParameters.set("paramRemstkcriteria", sosEnt.remStkCriteria)
        submitParameters.set("paramOrdNr", sosEnt.ordNr)
        submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
        submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
        
        /* To differentiate whether it is from main screen or from filter */
        submitParameters.set("isFromfilter", "true")

        log.debug("submitparameter SAFP: " + submitParameters)
        /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
        // setResponsePage(classOf[StockOrderCorrScreen], submitParameters) 
        mainPage.yellowPanel.isModalEnabled = false
        target.add(mainPage.getYellowPanel.modalpanel)
        val url = urlFor(classOf[StockOrderCorrScreen], submitParameters)
        target.appendJavaScript("window.location='" + url + "';")          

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
} // end of StockOrderCorrFilterPanel  class 
