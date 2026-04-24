package net.metrosystems.ufm.supplierassignment.comp

import scala.annotation.serializable
import scala.collection.JavaConversions._
import collection.JavaConversions._
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.supplierassignment.SAScreen
import org.apache.wicket.model.ResourceModel
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.label.MSLabel
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.Component
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.ufm.supplierassignment.SAValidation
import scala.collection.immutable.TreeMap
import scala.collection.mutable.HashMap
import java.util.Date
import net.metrosystems.ufm.supplierassignment.entity.SAFilterEntity
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.ufm.supplierassignment.entity.SAFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.SASelFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.SASelFilterEntity
import net.metrosystems.ufm.orderschema.entity.OSGroupDefEntity
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

class SAFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: SAScreen) extends MSFilterPanel(id, modal) {

  this.setOutputMarkupId(true)

  /** Get the date format from the root session */
  val dateFormat = ms.rootSession.dateFormat
  val dateFormatDb = RootApp.dateFormat
  val dcDBList = ms.dcDatabaseList.sorted
  var isSplitAllowed =false
  var islandStgNames = ListBuffer[String]() 
  
  //val islandStgLi = ms.islandStgLi
  //val islandStgNames = islandStgLi.filter(_.isIslandGroup).map(_.groupName).::(RootAppConstants.SPLIT_BASIC)

  /* HashMaps are maintained to track the selected values */
  //To preserve the order of the keys TreeMap is used 	
  //var assrtProdutMap = new TreeMap[String, Int]
  val cutoffMap = HashMap[Date, Int]()
  val delDaySIDList = ListBuffer[String]() //String format of Dates
  val cutoffList = List[String]("1", "2", "1+2")
  val assortTypeMap = HashMap[String, Int]()
  val projDelDayDcMap = HashMap[Int, List[SAFilterEntity]]()
  val puarList = ListBuffer[Int]()
  val proNameList = ListBuffer[String]()

  var projektID = inputParams.getValues("pid").head.toString()
  var assortment = inputParams.getValues("asrt").head.toString()
  val puar = inputParams.getValues("puar").head
  val rootSession = getSession().asInstanceOf[RootSession]
  


  /** Prepare the PUAR List */
//  ms.assrtdbList.map(a => puarList.append(a.puar))
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
//    val z = ms.screenPuarList.get("mainmenu_supplierassignment").get.map(_.toInt)
    val puars = ms.screenPuarList.get("mainmenu_supplierassignment") match {
      case Some(x) => ms.assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_supplierassignment").get)
      case None    => ms.assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }
  
  /** Prepare the Assortment List */
  val assortList = ms.assrtdbList.filter(elePuar => (elePuar.puar == puar.toInt && elePuar.isvalidDSDAsstrt==true))
   
  if (assortList.size > 0) buildFreshAssortMap(assortList)

  /**
   *  Get the assortment for the selected puar
   */
  def buildFreshAssortMap(fdList: List[AssortmentEntity]) = {
    proNameList.clear
    fdList.map(ele => proNameList.append(ele.assrtName))
  } //end of buildFreshAssortMap

  log.debug("assortment:" + assortment)

  /* Read values from page parameters */
  val varorderDay = dateFormat.parse(inputParams.get("od").toString)
  /*val tempDDDC = inputParams.get("dddc").toString
  val vardeliveryDayDC = if (tempDDDC != null && tempDDDC != "") dateFormat.parse(tempDDDC) else null*/
  var strorderDay = if (varorderDay != null) (RootApp.dateFormat format varorderDay).toString() else null
  var vardeliveryDaySID = inputParams.get("ddsid").toString
  var varcutOffTime: String = inputParams.get("cut").toString
  var varartWithQuant: java.lang.Boolean = inputParams.get("awq").toBoolean
  var varstoresWithQuant: java.lang.Boolean = inputParams.get("swq").toBoolean
  var varquantityGap = inputParams.get("qg").toString()
  val listQuantityGap = List[String]("", "<0", ">0", "=0") //List quantityGap option list -- Get it from DB
  val proStatus = inputParams.get("status").toString
  val varProValidFrom = if (inputParams.get("periodFrom").isNull() || inputParams.get("periodFrom").isEmpty()) null else dateFormat.parse(inputParams.get("periodFrom").toString)
  val varProValidUntill = if (inputParams.get("periodTo").isNull() || inputParams.get("periodTo").isEmpty()) null else dateFormat.parse(inputParams.get("periodTo").toString)

  var vstgrpname = inputParams.get("stgrpname").toString() 
  
  isSplitAllowed  = if (inputParams.get("isSplitAllowed").isNull() || inputParams.get("isSplitAllowed").isEmpty()) false else inputParams.get("isSplitAllowed").toBoolean
  
  
  /* Additional filter criteria */
  val varSgNo = inputParams.get("sgno").toString()
  val varArtNo = inputParams.get("artno").toString()
  val varSubSysNo = inputParams.get("subsysno").toString()
  val varArtDesc = inputParams.get("artdesc").toString()
  val varsupp = inputParams.get("supp").toString()
  val paramMerchGrp =  inputParams.get("paramMerchGrp").toString()
  val assortType = inputParams.getValues("assortType").head.toString()
  if (projektID == null || projektID.trim() == "") projektID = "0"
  var filterDataList = getFilterData(strorderDay, projektID.toInt, varcutOffTime)

  /**
   *  Supplier Assignment selected entity value object
   */
  var dspAssortment = if (assortment != null && assortment.equals("*")) null else assortment
  
  

  var saEntity = SASelFilterEntity(projektID.toInt, dspAssortment, puar.toInt, varorderDay, vardeliveryDaySID, varcutOffTime,
    varartWithQuant, varstoresWithQuant, varquantityGap, varSgNo, varArtNo, varSubSysNo, varArtDesc,paramMerchGrp, varsupp, null)
  saEntity.status_=(proStatus); saEntity.proValidFrom_=(varProValidFrom); saEntity.proValidUntill_=(varProValidUntill); saEntity.storeGroupName_=(vstgrpname);saEntity.assortType_=(assortType.toInt)

  if (!assortList.isEmpty && (saEntity.assrtName == null || saEntity.assrtName.equals("*") || saEntity.assrtName.trim.equals("") || getselProId == 0)) setInitialFilterData
        
    
  
//  var liosgrps =  ms.osmgGlue.loadGroups(saEntity.projektID, saEntity.orderDay, RootAppConstants.BBSU_TYP)    //projektID.toInt, varorderDay, RootAppConstants.BBSU_TYP
//  val islandStgNames = liosgrps.filter(_.isIslandGroup).map(_.groupName).::(RootAppConstants.SPLIT_BASIC)
  
  /**To set Initial filter data if assortment name in yellow panel is empty*/
  def setInitialFilterData() {
    saEntity.assrtName_=(assortList.head.assrtName); saEntity.projektID_=(assortList.head.projektID)
    setProjectInfo(saEntity)
    filterDataList = getFilterData(dateFormat format saEntity.orderDay toString (), saEntity.projektID)
    buildFreshMap(filterDataList)
    saEntity.deliveryDaySID_=(if (delDaySIDList.size > 0) delDaySIDList.head else "")
   // saEntity.deliveryDayDC_=(getDeliveryDayDC(saEntity))
  }

  def getselProId() = {
    val selProOption = ms.assrtdbList.filter(elePro => elePro.assrtName.equalsIgnoreCase(saEntity.assrtName)).headOption
    selProOption match { case Some(x) => selProOption.get.projektID case _ => 0 }
    
  }

  buildFreshMap(filterDataList)

  /**
   * Create Form component and all other components
   * to the form
   */

  val form = new Form("form")
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)

  val puarcmp = MSDropDownChoice("puarCombo", VarModel(saEntity.puar, saEntity.puar_=), puarList.distinct.toList, form)

  val assrtcmp = new DropDownChoice("assrt-name", VarModel(saEntity.assrtName, saEntity.assrtName_=), proNameList){
     override def getDefaultChoice(str:String):java.lang.CharSequence = ""
  }
  assrtcmp.setOutputMarkupId(true)
  //assrtcmp.setNullValid(true)
  form.add(assrtcmp)

  val orderDay = new MSRichDateTextField("orderDay", VarModel(saEntity.orderDay, saEntity.orderDay_=))
  orderDay.setOutputMarkupId(true)
  form.add(orderDay)

  val deliveryDaySID = new DropDownChoice("deliveryDaySID", VarModel(saEntity.deliveryDaySID, saEntity.deliveryDaySID_=), delDaySIDList){
     override def getDefaultChoice(str:String):java.lang.CharSequence = ""
  }
  deliveryDaySID.setOutputMarkupId(true)
  deliveryDaySID.setNullValid(false) 
  form.add(deliveryDaySID)

 /* val deliveryDayDC = new MSRichDateTextField("deliveryDayDC", VarModel(saEntity.deliveryDayDC, saEntity.deliveryDayDC_=))
  deliveryDayDC.setOutputMarkupId(true)
  form.add(deliveryDayDC)
  deliveryDayDC.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })*/

  val cutOffTime = new DropDownChoice("cutOffTime", VarModel(saEntity.cutOffTime, saEntity.cutOffTime_=), cutoffList)
  cutOffTime.setOutputMarkupId(true)
  form.add(cutOffTime)
  cutOffTime.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })

  val artWithQuant = MSCheckBox("artWithQuant", VarModel(saEntity.artWithQuant, saEntity.artWithQuant_=))
  artWithQuant.setOutputMarkupId(true)
  form.add(artWithQuant)

  val storesWithQuant = MSCheckBox("storesWithQuant", VarModel(saEntity.storesWithQuant, saEntity.storesWithQuant_=))
  storesWithQuant.setOutputMarkupId(true)
  form.add(storesWithQuant)

  val quantityGap = new DropDownChoice("quantityGap", VarModel(saEntity.quantityGap, saEntity.quantityGap_=), listQuantityGap)
  quantityGap.setOutputMarkupId(true)
  form.add(quantityGap)
  quantityGap.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })

  val storeGroups = new DropDownChoice("storeGroup", VarModel(saEntity.storeGroupName, saEntity.storeGroupName_=), islandStgNames)
  storeGroups.setOutputMarkupId(true)
  //storeGroups.setNullValid(true)
  form.add(storeGroups)
  storeGroups.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })
  
  val sgNo = new MSRichGenTextField("sgNo", VarModel(saEntity.sgNo, saEntity.sgNo_=))
  sgNo.setOutputMarkupId(true)
  form.add(sgNo)

  val artNo = new MSRichGenTextField("artNo", VarModel(saEntity.artNo, saEntity.artNo_=))
  artNo.setOutputMarkupId(true)
  form.add(artNo)

  val subSysNo = new MSRichGenTextField("subsysNo", VarModel(saEntity.subSysNo, saEntity.subSysNo_=))
  subSysNo.setOutputMarkupId(true)
  form.add(subSysNo)

  val artDesc = new MSRichGenTextField("artDesc", VarModel(saEntity.artDesc, saEntity.artDesc_=))
  artDesc.setOutputMarkupId(true)
  form.add(artDesc)

  val merchGrp = new MSRichGenTextField("merchGrp", VarModel(saEntity.merGroupId, saEntity.merGroupId_=))
  merchGrp.setOutputMarkupId(true)
  form.add(merchGrp)
  
  val supp = new MSRichGenTextField("supplier", VarModel(saEntity.supp, saEntity.supp_=))
  supp.setOutputMarkupId(true)
  form.add(supp)

  /**
   *  On change event on Assortment filed
   */
  puarcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      val proList = ms.assrtdbList.filter(elePuar => (elePuar.puar == saEntity.puar && elePuar.isvalidDSDAsstrt ==true))
      buildFreshAssortMap(proList)
      if (!proNameList.isEmpty) saEntity.assrtName_=(proNameList.head)
      saEntity.projektID_=(getselProId); saEntity.orderDay_=(DateUtil.today)
      setProjectInfo(saEntity)
      target.add(assrtcmp); 
      reloadData(target); target.add(storeGroups)
    }
  })

  /**
   *  On change event on Assortment filed
   */
  assrtcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      saEntity.projektID_=(getselProId)
      setProjectInfo(saEntity)
      saEntity.orderDay_=(DateUtil.today)
      reloadData(target); target.add(storeGroups)
      // reloadCriteria(filterDataList,target)
    }
  })

  /**
   *  On change event on DeliveryDaySID input field
   */
  deliveryDaySID.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      varcutOffTime = ""
  //    saEntity.deliveryDayDC_=(getDeliveryDayDC(saEntity))
      //target.add(deliveryDayDC)
    }
  })

  /**
   * On change event on OrderDay input field
   */
  orderDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (saEntity.orderDay == null) saEntity.orderDay_=(DateUtil.today)
      reloadData(target, false); target.add(storeGroups)
    }
  })

  var isFromOK = false

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      val sbRes = ms.validate.isValidFilterCriteria(saEntity)
      if (sbRes == null) {
        isFromOK = true
        onExecute(target)
      } else ms.showErrorMsg(sbRes.toString(), target)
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
   *  Get the delivery day dc and cutoff for the selected store delivery day
   */
  def buildFreshMap(filterDataList: List[SAFilterEntity], delDayStr: Option[String] = None) = {

    projDelDayDcMap.clear()
    if (filterDataList != null && filterDataList.size > 0) { projDelDayDcMap.put(filterDataList(0).projektID, filterDataList) }

    delDaySIDList.clear()
    for (le <- filterDataList.sortBy(_.deliveryDaySID)) {
      val dtDelDaySid = dateFormat.format(le.deliveryDaySID)
      if (dtDelDaySid != null && !(dtDelDaySid.trim().equals(""))) {
        val sidDelDay = dateFormat.format(le.deliveryDaySID)
        if (!delDaySIDList.contains(sidDelDay)) delDaySIDList += sidDelDay
      }

    }
    
    /* To related the islandstoregroup */
    islandStgNames.clear()
    if(isSplitAllowed){
    val liosgrps =  ms.osmgGlue.loadGroups(saEntity.projektID, saEntity.orderDay, RootAppConstants.BBST_TYP)    
    islandStgNames.appendAll(liosgrps.filter(_.isIslandGroup).map(_.groupName).::(RootAppConstants.SPLIT_BASIC))
    }
    setInitialValues
  } //end of buildFreshMap

  /**
   * To set the initial values, if any while showing the dialog.
   */
  def setInitialValues(): Unit = {
    /* Existence deliveryDay check */
    if (vardeliveryDaySID != null && !(vardeliveryDaySID.trim().equals(""))
      && delDaySIDList.contains(vardeliveryDaySID.trim())) {
      saEntity.deliveryDaySID = vardeliveryDaySID
    } else if (delDaySIDList.size > 0) {
      /* List of delivery days are available */
      saEntity.deliveryDaySID = delDaySIDList(0)
    }

  } //end of setInitialValues

  /**
   *  Returns a list of supplier assign filter entities
   */
  def getFilterData(orderday: String, intProduktid: Int, cutOffTime: String = "1+2"): List[SAFilterEntity] = {
    ms.saFilterGlue.loadAll(RootAppConstants.STAS, DateUtil.toSqlDate(orderday), intProduktid, cutOffTime)
  }

  /**
   * To get the delivery day dc.
   */
  def getDeliveryDayDC(saSelEnty: SASelFilterEntity): Date = {
    var result: Date = null
    try {
      var filterEntyOptionLi = projDelDayDcMap.get(saSelEnty.projektID)
      if (filterEntyOptionLi != None) {
        val filterEntyLi = filterEntyOptionLi.get
        val li = filterEntyLi.filter(ele => {
          ele.projektID == saSelEnty.projektID &&
            DateUtil.isSameDay(ele.orderDay, saSelEnty.orderDay) &&
            DateUtil.isSameDay(ele.deliveryDaySID, DateUtil.getDate(saSelEnty.deliveryDaySID))
        })
        if (li.size > 0) { result = if (li(0).deliveryDayDC.before(saEntity.orderDay)) saSelEnty.orderDay else li(0).deliveryDayDC }
      } //end of none check.
    } catch {
      case _: Throwable => { log.debug("Unable to get the delivery day dc") }
    }
    result
  } //end of getDeliveryDayDC

  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    val sbRes = ms.validate.isValidFilterCriteria(saEntity)
    if (isFromOK)
      doOnExecute(target)
    else if (sbRes == null)
      doOnExecute(target)
    else ms.showErrorMsg(sbRes.toString(), target)
    isFromOK = false
  } //end of onExecute

  def doOnExecute(target: AjaxRequestTarget) = {
    // if F8 shall be limited to execute only when modal is shown ...    
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        var submitParameters: PageParameters = new PageParameters
        submitParameters.set("pid", saEntity.projektID.toString())
        submitParameters.set("asrt", if (saEntity.assrtName == null) "" else saEntity.assrtName)
        submitParameters.set("puar", saEntity.puar.toString())
        submitParameters.set("dddc", if (saEntity.deliveryDayDC == null) "" else dateFormat format saEntity.deliveryDayDC toString)
        submitParameters.set("od", if (saEntity.orderDay == null) "" else dateFormat format saEntity.orderDay toString)
        submitParameters.set("ddsid", if (deliveryDaySID.getModelObject() == null) "" else saEntity.deliveryDaySID)
        submitParameters.set("cut", saEntity.cutOffTime.toString())
        submitParameters.set("awq", saEntity.artWithQuant)
        submitParameters.set("swq", saEntity.storesWithQuant)
        submitParameters.set("qg", if (saEntity.quantityGap == null) "" else saEntity.quantityGap)
        submitParameters.set("stgrpname", if (saEntity.storeGroupName == null || saEntity.storeGroupName.isEmpty()) "" else saEntity.storeGroupName)

        /* Additional filter criteria */
        submitParameters.set("sgno", if (saEntity.sgNo == null) "" else saEntity.sgNo)
        submitParameters.set("artno", if (saEntity.artNo == null) "" else saEntity.artNo)
        submitParameters.set("subsysno", if (saEntity.subSysNo == null) "" else saEntity.subSysNo)
        submitParameters.set("artdesc", if (saEntity.artDesc == null) "" else saEntity.artDesc)
        submitParameters.set("supp", if (saEntity.supp == null) "" else saEntity.supp)
        submitParameters.set("periodFrom", if (saEntity.proValidFrom == null) "" else dateFormat format saEntity.proValidFrom toString)
        submitParameters.set("periodTo", if (saEntity.proValidUntill == null) "" else dateFormat format saEntity.proValidUntill toString)
        submitParameters.set("status", if (saEntity.status == null) "" else saEntity.status)
        submitParameters.set("assortType",saEntity.assortType)
        submitParameters.set("isSplitAllowed",  isSplitAllowed)
        submitParameters.set("paramMerchGrp", saEntity.merGroupId)
        submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
        submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
        // setProjectInfoParams(submitParameters)

        /* To differentiate whether it is from main screen or from filter */
        submitParameters.set("isFromFilter", "true")

        log.info("submitparameter SAFP: " + submitParameters)

        ms.yellowPanel.isModalEnabled = false
        target.add(ms.getYellowPanel.modalpanel)
        val url = urlFor(classOf[SAScreen], submitParameters)
        target.appendJavaScript("window.location='" + url + "';")

        // setResponsePage(classOf[SAScreen], submitParameters)
      } catch {
        case e: Throwable => log.error("Unable to set the selected values in filter:" ,e)
      }
    } else {
      log.debug("called F8, but no modal.shown ...")
    }
  }

  /** to Set project information in submit page parameters*/
  def setProjectInfo(saEntity: SASelFilterEntity) {
    val selProOption = ms.assrtdbList.filter(elePro => elePro.projektID.equals(saEntity.projektID)).headOption
    selProOption match {
      case Some(x) => {
        saEntity.status_=(selProOption.get.status)
        saEntity.proValidFrom = (selProOption.get.validFrom)
        saEntity.proValidUntill = (selProOption.get.validUntil)
        saEntity.assortType_=(selProOption.get.assortType)
        isSplitAllowed = selProOption.get.isSplitAllowed
      } case _ => log.debug("project id not matched...")
    }
  }
  /** reload filter data*/
  def reloadData(target: AjaxRequestTarget, isAdlDataClr: Boolean = true) {
    vardeliveryDaySID = ""; varcutOffTime = ""
    filterDataList = getFilterData(dateFormat format saEntity.orderDay toString (), saEntity.projektID)
    buildFreshMap(filterDataList)
    saEntity.deliveryDaySID_=(if (delDaySIDList.size > 0) delDaySIDList.head else "")
   // saEntity.deliveryDayDC_=(getDeliveryDayDC(saEntity))
    target.add(orderDay); target.add(deliveryDaySID); 
    //target.add(deliveryDayDC)
    if (isAdlDataClr) {
      saEntity.cutOffTime_=("1"); saEntity.artWithQuant_=(false); saEntity.storesWithQuant_=(false); saEntity.quantityGap_=("")
      saEntity.sgNo_=(""); saEntity.artNo_=(""); saEntity.subSysNo_=(""); saEntity.artDesc_=(""); saEntity.supp_=("")
      target.add(cutOffTime); target.add(artWithQuant); target.add(storesWithQuant); target.add(quantityGap)
      target.add(sgNo); target.add(artNo); target.add(subSysNo); target.add(artDesc); target.add(supp)
    }
  }

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    // saEntity = ms.tempFltrEnty
    ms.removeMsg(target)
    target.add(getPage())
    modal.close(target)
  }

  /*override def onInitialize() {
    super.onInitialize()
     ms.tempFltrEnty = SASelFilterEntity(projektID.toInt, dspAssortment, puar.toInt, varorderDay, vardeliveryDaySID, varcutOffTime,
    varartWithQuant, varstoresWithQuant, varquantityGap, varSgNo, varArtNo, varSubSysNo, varArtDesc, varsupp, vardeliveryDayDC)
  ms.tempFltrEnty.status_=(proStatus); ms.tempFltrEnty.proValidFrom_=(varProValidFrom); ms.tempFltrEnty.proValidUntill_=(varProValidUntill)
  } //end of onInitialize
*/
} // end of SAFilterPanel  class 
