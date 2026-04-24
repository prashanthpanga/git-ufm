package net.metrosystems.ufm.orderschema.osdefinition.comp

import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.Buffer
import scala.collection.mutable.HashMap
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.orderschema.entity.OSGlue
import net.metrosystems.ufm.orderschema.entity.OSGroupEntity
import net.metrosystems.ufm.orderschema.osdefinition.entity.OSDefinitionFilterEntity
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsValidation
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.validation.validator.PatternValidator
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.util.MSCompVisibility
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.orderschema.entity.OSGroupEntity
import net.metrosystems.ufm.orderschema.osdefinition.OrderGroupDrop
import org.apache.wicket.markup.html.form.ChoiceRenderer
import org.apache.wicket.model.PropertyModel;
import org.apache.wicket.markup.html.form.{IChoiceRenderer, DropDownChoice, _}
import org.apache.wicket.model.Model ;
import net.metrosystems.base.web.RootAppConstants
class OSDefinitionFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, mainPage: OSDetailsScreen) extends MSFilterPanel(id, modal) {

  val osGlue = new OSGlue()
  val validate = new OSDetailsValidation(mainPage)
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
  /*  val z = mainPage.screenPuarList.get("mainmenu_orderscheme").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = mainPage.screenPuarList.get("mainmenu_orderscheme") match {
      case Some(x) => rootSession.getAllEksg.map(assortment => assortment.eksg.toString()).distinct.intersect(mainPage.screenPuarList.get("mainmenu_orderscheme").get)
      case None    => rootSession.getAllEksg.map(assortment => assortment.eksg.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }
 
  
  /* Get the list of available Assortments  w.r.t user rights from the database 
  val assrtdbList: List[AssortmentEntity] = rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)
  assrtdbList.map(a => puarList.append(a.puar)) */ 
 
  
  /* Read values from page parameters */
  var paramPUAR = inputParams.get("paramPUAR").toString()
  
  var tempValidFrom = inputParams.get("paramValidFrom").toString()  
  var validFromParam = if (tempValidFrom != null && !tempValidFrom.equals(""))
    dateFormat.parse(tempValidFrom)
  else null
  
  var existGroups =  loadInitialData(paramPUAR,  validFromParam)    
  var groupChoseList = existGroups.map(grp => {new  OrderGroupDrop(""+grp.disID,grp.name)}).toBuffer
  var defLi:Buffer[String] = new ListBuffer() 
  var grpIdParam   = inputParams.get("paramGroupId").toString()
  var grpNameParam = inputParams.get("paramGroupName").toString()
  var defIdParam   = inputParams.get("paramDefId").toString()
  var defRowIdParam = if(inputParams.get("paramDefRowId").isNull() || inputParams.get("paramDefRowId").isEmpty()) 0 
                      else inputParams.get("paramDefRowId").toString().toInt
  
  /* Article search params */
  var searchArtNos   = if(inputParams.get("paramSearchArtNos").isNull()) "" else inputParams.get("paramSearchArtNos").toString()
  var searchArtDescs = if(inputParams.get("paramSearchArtDecs").isNull()) "" else inputParams.get("paramSearchArtDecs").toString()
  var searchVarNos   = if(inputParams.get("paramSearchVarNos").isNull()) "" else inputParams.get("paramSearchVarNos").toString()  
  
  var defValidFromParam = inputParams.get("paramDefValidFrom").toString()
  
  var reqPuarParam = if (paramPUAR != null && !paramPUAR.trim.equals("")) paramPUAR.toInt else puarList.head
  
  if(grpNameParam != null && !(grpNameParam.trim().equals(""))) {
    val fiteredGroups = existGroups.filter(_.name.trim().equals(grpNameParam.trim()))
    if(fiteredGroups.size > 0) defLi.appendAll(fiteredGroups(0).lbDefs.map(ele => dateFormat.format(ele.validFrom)))   
  }    
  log.debug("paramPUAR:" + paramPUAR + "  validFromParam:" + validFromParam + 
            "  grpIdParam:" + grpIdParam +"  grpNameParam:" + grpNameParam + "  defIdParam:" + defIdParam + "  defValidFrom:" + defValidFrom)
  
  /* Prepare the filter entity with existing data */             
  var reqGrpIdParam = if(grpIdParam == null || grpIdParam == None || grpIdParam.trim().equals("") || grpIdParam.trim().equals("None")) -1 else grpIdParam.toInt  
  var reqDefIdParam = if(defIdParam == null || defIdParam == None || defIdParam.trim().equals("") || defIdParam.trim().equals("None")) -1 else defIdParam.toInt  
  val osdfEnty = OSDefinitionFilterEntity(reqPuarParam, validFromParam, reqGrpIdParam, 
      if(grpNameParam == null) "" else grpNameParam, reqDefIdParam, "", defValidFromParam, null, defRowIdParam)
  osdfEnty.artNrs_=(searchArtNos); osdfEnty.artDecs_=(searchArtDescs); osdfEnty.varNrs_=(searchVarNos);

  /** Create Form component and all other components to the form */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)
  
  val btnWmc = new WebMarkupContainer("btnwmc")
  btnWmc.setOutputMarkupId(true)

  var purArea = new DropDownChoice("puarList", VarModel(osdfEnty.puar, osdfEnty.puar_=), puarList.distinct)
  purArea.setOutputMarkupId(true)
  purArea.setNullValid(false)
  f7FocusComp = purArea
  form.add(purArea)
  
  val validFrom = new MSRichDateTextField("validFrom", VarModel(osdfEnty.validFrom, osdfEnty.validFrom_=))
  validFrom.setOutputMarkupId(true)
  validFrom.setVisible(true)
  form.add(validFrom)
  var selectedGroup = new OrderGroupDrop( ""+osdfEnty.groupId,osdfEnty.groupName)
  var groupName = new DropDownChoice("osGroupList", VarModel(selectedGroup,selectedGroup_=),groupChoseList,
     new IChoiceRenderer[OrderGroupDrop] {
        override def getDisplayValue(elem: OrderGroupDrop) = elem.toString()
        override def getIdValue(elem: OrderGroupDrop, index: Int) =elem.name 
      })

  groupName.setOutputMarkupId(true) 
  groupName.setNullValid(true)
  form.add(groupName)
  
  var defValidFrom = new DropDownChoice("osDefList", VarModel(osdfEnty.defValidFrom, osdfEnty.defValidFrom_=), defLi)
  defValidFrom.setOutputMarkupId(true)
  defValidFrom.setNullValid(true)
  form.add(defValidFrom)
  defValidFrom.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })

  val srchartno = new MSRichGenTextField("srch_artno", VarModel(osdfEnty.artNrs, osdfEnty.artNrs_=))
  srchartno.setOutputMarkupId(true)
  srchartno.add(new PatternValidator("[0-9<>=,; ]+"))
  form.add(srchartno)
  
  val srchdesc = new MSRichGenTextField("srch_desc", VarModel(osdfEnty.artDecs, osdfEnty.artDecs_=))
  srchdesc.setOutputMarkupId(true)
  form.add(srchdesc)
  
  val srchvarno = new MSRichGenTextField("srch_varno", VarModel(osdfEnty.varNrs, osdfEnty.varNrs_=))
  srchvarno.setOutputMarkupId(true)
  srchvarno.add(new PatternValidator("[0-9<>=,; ]+"))
  form.add(srchvarno)
  
  /**
   *  On change event on Assortment filed
   */
  purArea.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {      
      groupChoseList.clear(); defLi.clear();
      if (osdfEnty.validFrom != null) {
        osdfEnty.groupName = ""
        existGroups = mainPage.getEntityData(osdfEnty.puar, osdfEnty.validFrom)
        groupChoseList.appendAll(existGroups.map(grp => new OrderGroupDrop( ""+grp.disID, grp.name)))           
      }       
      target.add(groupName)
      target.add(defValidFrom)
      target.add(btnWmc)
    }//end of onUpdate
  }) 
  
  /**
   *  On change event on Assortment filed
   */
  validFrom.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {      
      groupChoseList.clear(); defLi.clear();
      if (osdfEnty.validFrom != null) { 
        osdfEnty.groupName = ""
        existGroups = mainPage.getEntityData(osdfEnty.puar, osdfEnty.validFrom)
        groupChoseList.appendAll(existGroups.map(grp => new OrderGroupDrop( ""+grp.disID, grp.name)).toBuffer)           
      }       
      target.add(groupName)
      target.add(defValidFrom)
      target.add(btnWmc)
    }//end of onUpdate
  }) 
  
  /**
   *  On change event on Assortment filed
   */
  groupName.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {    
      defLi.clear();
      if(selectedGroup!=null){
      osdfEnty.groupName=selectedGroup.name
      if (existGroups != null && existGroups.size > 0 && osdfEnty.groupName != null && !osdfEnty.groupName.trim().equals("")) {
        val filteredGroups = existGroups.filter((x) => {x.name.trim.equals(osdfEnty.groupName.trim)})
        if (filteredGroups.size > 0) {
          defLi.appendAll(filteredGroups(0).lbDefs.map(ele => dateFormat.format(ele.validFrom)))
          if(defLi.size > 0) osdfEnty.defValidFrom = defLi(0)
        }          
        //
        }//end of grp check.
      }
      target.add(groupName)
      target.add(defValidFrom)
      target.add(btnWmc)
      
 
    }//end of onUpdate
  }) 
  
  /**
   * To check whether the given filter criteria is valid or not.
   */
  def isValidFilterCriteria(target: AjaxRequestTarget): Boolean = {
    var sbRes = new StringBuffer()
    
    /* Check for puar valid input */
    sbRes = validate.isValidPuarCriteria(osdfEnty)
    if (sbRes != null) { mainPage.showErrorMsg(sbRes.toString(), target); return false }
    
    /* To do any kind of input validation */
    sbRes = validate.isValidAdlFilterCriteria(osdfEnty)
    if(sbRes.length > 0) mainPage.showErrorMsg(sbRes.toString(), target)
    else if(sbRes.length() > 0) mainPage.showInfo("invalidValidFromDate", target) 
    
    if (sbRes.length == 0) true else false
  } //end of doValidate

  
  val okMCS = MSCompSettings(() => (osdfEnty.groupName != null && !osdfEnty.groupName.trim().equals("")))
  var isFromOK = false
  /** OK button of a dialog */
  var okSubmitLink = new AjaxSubmitLink("ok", form) with MSCompVisibility {
    var msSettings = okMCS
  
    override def onSubmit(target: AjaxRequestTarget, form: Form[_]) {
      if(selectedGroup!=null){
      if (isValidFilterCriteria(target)) {
        super.onSubmit()
        isFromOK = true
        onExecute(target)
      }
    }
      else{
       onAbort(target)
      }
    }
    override def onError(target: AjaxRequestTarget, form: Form[_]) {}
    
    override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
      super.updateAjaxAttributes(attributes);
      attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
    }
  }
  form.add(btnWmc.add(okSubmitLink))

  /** Cancel button of a dialog */
  val cancelLink = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })

  form.add(btnWmc.add(cancelLink))

  /**
   * To set the initial values, if any while showing the dialog.
   */
  def setInitialValues(): Unit = {} //end of setInitialValues

  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    if (isFromOK) {      
      doOnExecute(target)
    } else if (isValidFilterCriteria(target)) {
      doOnExecute(target)
    }
      
    isFromOK = false
  }//end of onExecute  

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    //if F8 shall be limited to execute only when modal is shown ...    
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      var assName = ""
      try {
        var submitParameters: PageParameters = new PageParameters
        submitParameters.set("paramPUAR", osdfEnty.puar.toInt)
        submitParameters.set("paramValidFrom", dateFormat format osdfEnty.validFrom toString)        
        submitParameters.set("paramGroupName", osdfEnty.groupName)
        
        doSetRequiredInfo(osdfEnty)
        osdfEnty.noHolidayShift= osGlue.getOSGDefNoHolidayShift(DateUtil.getDate(osdfEnty.defValidFrom), osdfEnty.defId)
        submitParameters.set("paramDefNoHolidayShift", osdfEnty.noHolidayShift)
        
        submitParameters.set("paramDefValidFrom", osdfEnty.defValidFrom)
        submitParameters.set("paramGroupId", osdfEnty.groupId)
        submitParameters.set("paramDefId", osdfEnty.defId)
        submitParameters.set("paramDefName", osdfEnty.defName)        
        submitParameters.set("paramDefValidTill", osdfEnty.defValidTill)
        submitParameters.set("paramDefRowId", osdfEnty.rowId)
        
        /* Article search parameters */
        submitParameters.set("paramSearchArtNos", osdfEnty.artNrs)
        submitParameters.set("paramSearchArtDecs", osdfEnty.artDecs)
        submitParameters.set("paramSearchVarNos", osdfEnty.varNrs)
                
        /* To differentiate whether it is from main screen or from filter */
	      submitParameters.set("isFromfilter", "true")

        submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
        submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
        
        log.debug("submitparameter for OS: " + submitParameters)
        /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
        //setResponsePage(classOf[OSDetailsScreen], submitParameters)
        mainPage.yellowPanel.isModalEnabled = false
        target.add(mainPage.getYellowPanel.modalpanel)
        val url = urlFor(classOf[OSDetailsScreen], submitParameters)
        target.appendJavaScript("window.location='" + url + "';")         
      } catch {
        case e: Throwable => log.error("Unable to set the selected values in filter:" ,e)
      }
    } else {
      log.debug("called F8, but no modal.shown ...")
    }//end of model visibility check.
  }//end of doOnExecute
  
  /**
   * Based on the selected filter info, the rem.info need to be set from existing groups
   */
  def doSetRequiredInfo(osdfEnty: OSDefinitionFilterEntity): Unit = {
    osdfEnty.groupName match {
      case null => {
        log.debug("Selected group name is null")
      }

      case _ => {
        val filterGrpLi = existGroups.filter(_._name.trim().equals(osdfEnty.groupName.trim))
        if (filterGrpLi.size > 0) {
          val filterGrp = filterGrpLi(0)
          osdfEnty.groupId_=(filterGrp._id.get)
          if (osdfEnty.defValidFrom != null && !(osdfEnty.defValidFrom.trim().equals(""))) {
            var selDefFromDt = DateUtil.getDate(osdfEnty.defValidFrom)
            val filterDefLi = filterGrp.lbDefs.filter(ele => DateUtil.isSameDay(ele.validFrom, selDefFromDt))
            if (filterDefLi.size > 0) {
              var filterDef = filterDefLi(0)
              osdfEnty.defId_=(filterDef._id.get)
              osdfEnty.defName_=(filterDef.comment)
              if (filterDef._validTill != null) osdfEnty.defValidTill_=(dateFormat.format(filterDef._validTill))
              else osdfEnty.defValidTill_=("")
            } else {
              osdfEnty.defId_=(-1); osdfEnty.defName_=(""); osdfEnty.defValidTill_=("");
            }
          } else {
            /* Take the first definition from osgroup and assign those values */
            val firstDef = filterGrp.lbDefs(0)
            osdfEnty.defId_=(firstDef._id.get)
            osdfEnty.defName_=(firstDef.comment)
            osdfEnty.defValidFrom_=(dateFormat.format(firstDef._validFrom))
            if (firstDef._validTill != null) osdfEnty.defValidTill_=(dateFormat.format(firstDef._validTill))
            else osdfEnty.defValidTill_=("")
          } //end of def null check      
        } else {
          osdfEnty.groupId_=(-1); osdfEnty.defId_=(-1); osdfEnty.defName_=(""); osdfEnty.defValidTill_=("");
        } //end of size check. 
      }//end of case. 
      
    }//end of match
    
          
  }//end of doSetRequiredInfo

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  }
  
  def loadInitialData(puar:String, validFrom:Date):List[OSGroupEntity] = {
    var liResult: List[OSGroupEntity] = List()
    try {      
      liResult = osGlue.loadAllOSGorups(puar.toInt, DateUtil.toSqlDate(validFrom), false)       
    } catch {
      case e:Exception => { log.error("Failed to load initial data:" ,e) }
    }
    
    osGlue.filterDate_=(Option(validFromParam))
    liResult.foreach(_.osGlue_=(osGlue))    
    
    liResult
  }//end of loadInitialData
  
  
  /**
   * Start Form processing via Ajax ... .
   *  be sure that all FormComponents are already added to the form!!!
   */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
} //end of StockOrderFilterPanel  class