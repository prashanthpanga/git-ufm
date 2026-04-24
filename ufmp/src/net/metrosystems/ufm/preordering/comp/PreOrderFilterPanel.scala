package net.metrosystems.ufm.preordering.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.ufm.project.ProjectScreen
import net.metrosystems.ufm.project.entity.ProjectSelFilterEntity
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.preordering.PreOrderingScreen
import scala.collection.JavaConversions._
import collection.JavaConversions._
import scala.collection.JavaConversions.bufferAsJavaList
import org.apache.wicket.markup.html.form.DropDownChoice
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.ufm.preordering.entity.PreOrderSelFilterEntity
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import scala.collection.mutable.HashMap
import java.util.Date
import net.metrosystems.ufm.preordering.PreOrderingScreen
import net.metrosystems.ufm.storegroup.entity.STGGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.storegroup.entity.STGFilterEntity
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
class PreOrderFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: PreOrderingScreen) extends MSFilterPanel(id, modal) {
  this.setOutputMarkupId(true)
  val dateFormat = RootApp.dateFormat

  /** Get the page parameters */

  val rootSession = getSession().asInstanceOf[RootSession]

  val assortTypeMap = HashMap[String, Int]()

  val puarList = ListBuffer[Int]()
  
  val execListTemp = ListBuffer[Int]()
  val statusList = List(RootAppConstants.PREPARE,RootAppConstants.PUBLISH )
  val proNameList = ListBuffer[String]()
  val projList = ms.getpreOrdertGlue.getAllProjects()
  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  
   /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    val puars = ms.screenPuarList.get("mainmenu_supplierassignment") match {
      case Some(x) => ms.assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_supplierassignment").get)
      case None    => ms.assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }

  }
  
  
  /**
   *  Get the assortment for the selected puar
   */
  def buildFreshAssortMap(fdList: List[AssortmentEntity]) = {
    proNameList.clear;proNameList.append("")
    fdList.map(ele => proNameList.append(ele.assrtName))
  } //end of buildFreshAssortMap

  
  
  /* Get the list of flowType (bbxd,sd) */
  var flowTypeList: ListBuffer[String] = new ListBuffer[String]();
  flowTypeList += ("", RootAppConstants.PREPARE, RootAppConstants.PUBLISH)
  var islandStgNames = ListBuffer[String]()

  

  val stgList = ListBuffer[(Int, Int, String)]()
  val stgNameIdMap = HashMap[String, Int]()
  val stgNameList = ListBuffer[String]()
  def getSTGInfo() {
    stgList.clear
    stgList.++=(new STGGlue(STGFilterEntity(0, filterEnty.puar, "Pre-Order")).getAllGroupsinfo4PRE)
  }

  def loadSTGInfo = {
    stgNameIdMap.clear; stgList.filter(_._1 == filterEnty.projektID).map(ele => stgNameIdMap.+=(ele._3 -> ele._2))
    stgNameList.clear; stgNameList.append(""); stgNameIdMap.keySet.toList.sorted.map(stgNameList.append(_))
  }

  /**
   * Refreshing the assortment list based on the puar value.
   */

  def getselProId() = {
    val selProOption = ms.assrtdbList.filter(elePro => elePro.assrtName.equalsIgnoreCase(filterEnty.assrtName)).headOption
    selProOption match { case Some(x) => selProOption.get.projektID case _ => 0 }
  }

  var entity: PreOrderSelFilterEntity = null
  val isFromFilter = inputParams.get("isFromFilter").toString
  
  
  var projektID1 = inputParams.getValues("pid").head.toString()
  if (projektID1 == null || projektID1.trim() == "") projektID1 = "0"
  
  
 val projektID =  if(projektID1.trim()=="") 0 else projektID1.toInt 
  
  val assortment = inputParams.get("asrt").toString()
  val puar = inputParams.get("puar").toString()
  
  
  
   var execId1 = inputParams.getValues("excId").head.toString()
  if (execId1 == null || projektID1.trim() == "") execId1 = "0"

  var execId = if(execId1.trim()=="") 0 else execId1.toInt

  val orderDay = new Date

  var status = inputParams.get("status").toString()
  var status1 = inputParams.get("status").toString()
  var stGropName = inputParams.get("stgrpname").toString()
  val prmOrderDay = inputParams.get("paramSalesDayFrom").toString
  val prmOrderDayUntil = inputParams.get("paramSalesDayTo").toString
  val prmDelDayFrom = inputParams.get("paramStoreCaptureFrom").toString
  val prmDelDayUntil = inputParams.get("paramStoreCaptureTo").toString

  var paramSalesDayFrom: Date = (prmOrderDay != null & !prmOrderDay.equals("")) match {
    case true => try {
      dateFormat.parse(prmOrderDay)
    } catch {
      case _: Throwable => { log.error("Unable to parse the date:" + prmOrderDay); null }
    } //end of try.
    case _ => null
  }
  var paramSalesDayTo: Date = (prmOrderDayUntil != null & !prmOrderDayUntil.equals("")) match {
    case true => try {
      dateFormat.parse(prmOrderDayUntil)
    } catch {
      case _: Throwable => { log.error("Unable to parse the date:" + prmOrderDay); null }
    } //end of try.
    case _ => null
  }

  var paramStoreCaptureFrom: Date = (prmDelDayFrom != null & !prmDelDayFrom.equals("")) match {
    case true => try {
      dateFormat.parse(prmDelDayFrom)
    } catch {
      case _: Throwable => { log.error("Unable to parse the date:" + prmDelDayFrom); null }
    } //end of try.
    case _ => null
  }

  var paramStoreCaptureTo: Date = (prmDelDayUntil != null & !prmDelDayUntil.equals("")) match {
    case true => try {
      dateFormat.parse(prmDelDayUntil)
    } catch {
      case _: Throwable => { log.error("Unable to parse the date:" + prmDelDayUntil); null }
    } //end of try. 
    case _ => null
  }

  entity = PreOrderSelFilterEntity(projektID, assortment, puar.toInt, paramSalesDayFrom, paramSalesDayTo, paramStoreCaptureFrom, paramStoreCaptureTo, stGropName, status,status1, execId)

  entity.userID_=(rootSession.userId()); entity.storeGroupName_=(stGropName)
  if(entity.storeGroupName!=null)
 entity.storeGroupName.nonEmpty match {
    case true => {
      val selIslandStgLi = stgNameIdMap.filter(ele=>ele._1.equalsIgnoreCase(entity.storeGroupName))
      if (selIslandStgLi.nonEmpty) { entity.storeGroupID_=(Some(selIslandStgLi.head._2) )} else entity.storeGroupID = None
    }
    case false => entity.storeGroupID = None
  }
  entity.userID_=(ms.session.userId())

  log.debug("isFromFilter:" + isFromFilter)

  var filterEnty = entity

  
 // execList.++=(projList.filter(elePuar => elePuar.puar == puar.toInt).map(ele => ele.preOrderId.toInt))
  val assortList = assrtdbList.filter(elePuar => elePuar.puar == puar.toInt)
  if (assortList.size > 0) buildFreshAssortMap(assortList)
  
  
  
  val execList =   projList.filter(ele => ele.puar ==puar.toInt &&(if(status1!=null &&status1!="")ele.status.equalsIgnoreCase(filterEnty.flowType) else true)).map(_.preOrderId.toInt)
  if (execList.size > 0) buildFreshExecMap(execList)
  getSTGInfo
  loadSTGInfo
  filterEnty.storeGroupName=stGropName
 
  if(filterEnty.storeGroupName==null ||filterEnty.storeGroupName.equals("")){
    getselProId()
    loadSTGInfo
  }

  def buildFreshExecMap(fdList: ListBuffer[Int]) = {
    execListTemp.clear;
    fdList.map(ele => execListTemp.append(ele))
  } //end of buildFreshAssortMap

  /**
   * Create Form component and all other components
   * to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  val puarcmp = MSDropDownChoice("puarCombo", VarModel(filterEnty.puar, filterEnty.puar_=), puarList.distinct.toList, form)

  puarcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      val proList = ms.assrtdbList.filter(elePuar => elePuar.puar == filterEnty.puar)
      getSTGInfo
      buildFreshAssortMap(proList)
      val listIds=projList.filter(ele => ele.puar == filterEnty.puar).map(_.preOrderId.toInt)
      buildFreshExecMap(listIds)
      if (!proNameList.isEmpty) filterEnty.assrtName_=(proNameList.head)
      filterEnty.projektID_=(getselProId)
      getSTGInfo
      loadSTGInfo
      target.add(assrtcmp)
      target add storeGroups1
      target.add(execIdComp)
    }
  })
  val assrtcmp = new DropDownChoice("assrt-name", VarModel(filterEnty.assrtName, filterEnty.assrtName_=), proNameList)
  assrtcmp.setOutputMarkupId(true)
  //assrtcmp.setNullValid(true)
  form.add(assrtcmp)

  assrtcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (filterEnty.assrtName != "") filterEnty.projektID_=(getselProId) else filterEnty.projektID = 0
      getSTGInfo
      loadSTGInfo
      target add storeGroups1
    }
  })

  val SalesDateValidFromComp = new MSRichDateTextField("SalesDateValidFrom", VarModel(filterEnty.SalesDateValidFrom, filterEnty.SalesDateValidFrom_=))
  SalesDateValidFromComp.setOutputMarkupId(true)
  form.add(SalesDateValidFromComp)
  SalesDateValidFromComp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })

  val SalesDateValidToComp = new MSRichDateTextField("SalesDateValidTo", VarModel(filterEnty.SalesDateValidUntill, filterEnty.SalesDateValidUntill_=))
  SalesDateValidToComp.setOutputMarkupId(true)
  form.add(SalesDateValidToComp)
  SalesDateValidToComp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })
  
  val storeGroups1 = new DropDownChoice("storeGroup1", VarModel(filterEnty.storeGroup, filterEnty.storeGroup_=), stgNameList)
  storeGroups1.setOutputMarkupId(true)
 // storeGroups1.setNullValid(true)
  form.add(storeGroups1)
  storeGroups1.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })

     
  var flowType1 = new DropDownChoice("flowType1", VarModel(filterEnty.flowType, filterEnty.flowType_=), flowTypeList)
  flowType1.setOutputMarkupId(true)
  form.add(flowType1)
  
   flowType1.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        def onUpdate(target: AjaxRequestTarget) {
          //target.add(Sda1);
        }
      })


  
  flowType1.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      
     {
       val listIds=projList.filter(ele => ele.puar == filterEnty.puar &&  (if(filterEnty.flowType!=null &&filterEnty.flowType!="")ele.status.equalsIgnoreCase(filterEnty.flowType) else true)).map(_.preOrderId.toInt)
      buildFreshExecMap(listIds)
       target.add(execIdComp)
      }
      
      
    }
  })
  
  val execIdComp = new DropDownChoice("execId", VarModel(filterEnty.execId, filterEnty.execId_=), execListTemp.sorted)
  execIdComp.setOutputMarkupId(true)
  execIdComp.setNullValid(true)
  form.add(execIdComp)
  execIdComp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      
     
    }
  })

  /** To add the enter key behavior */
  //  form.add(new RuturnBehavior(onExecute))
  form.add(KeyBehavior(13, onExecute))
  form.add(KeyBehavior(119, onExecute))

  var isFromOK = false

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      var sbRes = null //ms.validate.isValidFilterCriteria(filterEnty)
      if (modal.isShown()) {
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
      var sbRes =  ms.validate.isValidPuarCriteria(filterEnty)
      if (sbRes != null) { ms.showErrorMsg(sbRes.toString(), target);  }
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
        if (true) {
          doRespond(target)
        } else {
          ms.showInfoMsg(ms.getKeyVal("incorrectSupName"), target)
        }
      } catch {
        case e: Throwable => log.error("Unable to set the selected values in filter:", e)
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
    filterEnty =  ms.selFLEnty// null //ms.tempFltrEnty
    target.add(ms.feedbackPanel)
    target.add(getPage())
    modal.close(target)
  } //end of onAbort

  def doRespond(target: AjaxRequestTarget) = {
    log.info("...called doRespond")
    var submitParameters: PageParameters = new PageParameters
    entity = PreOrderSelFilterEntity(projektID, assortment, puar.toInt, paramSalesDayFrom, paramSalesDayTo, paramStoreCaptureFrom, paramStoreCaptureTo, stGropName, status,status1, execId)
    entity.storeGroupName_=(filterEnty.storeGroup)
    //entity.storeGroup=(filterEnty.storeGroupName)
    entity.storeGroup_=(filterEnty.storeGroup)
 entity.storeGroupName.nonEmpty match {
    case true => {
      val selIslandStgLi = stgNameIdMap.filter(ele=>ele._1.equalsIgnoreCase(entity.storeGroup))//filter(_.equalsIgnoreCase(entity.storeGroupName))
      if (selIslandStgLi.nonEmpty) { entity.storeGroupID_=(Some(selIslandStgLi.head._2) )} else entity.storeGroupID = None
    }
    case false => entity.storeGroupID = None
  }
    submitParameters.set("pid", filterEnty.projektID)
    submitParameters.set("asrt", filterEnty.assrtName)
    submitParameters.set("puar", filterEnty.puar)
    submitParameters.set("excId", filterEnty.execId)
    submitParameters.set("status", filterEnty.flowType)
    submitParameters.set("od", dateFormat format filterEnty.orderDay toString)
    submitParameters.set("paramstoreGroupID", if(entity.storeGroupID.isDefined)entity.storeGroupID.get else 0)
    submitParameters.set("stgrpname", if (filterEnty.storeGroup == null || filterEnty.storeGroup.isEmpty()) "" else filterEnty.storeGroup)
    submitParameters.set("paramSalesDayFrom", if (filterEnty.SalesDateValidFrom == null) "" else dateFormat format filterEnty.SalesDateValidFrom toString)
    submitParameters.set("paramSalesDayTo", if (filterEnty.SalesDateValidUntill == null) "" else dateFormat format filterEnty.SalesDateValidUntill toString)

    submitParameters.set("paramStoreCaptureFrom", dateFormat format new Date toString)
    submitParameters.set("paramStoreCaptureTo", dateFormat format new Date toString)
    submitParameters.set("isFromFilter", "true")
    //To differentiate whether it is from main screen or from filter 
    if (!inputParams.get("isReprotScreen").isNull && !inputParams.get("isReprotScreen").isEmpty())
      // dosetSubmitParameters(submitParameters)

      log.info("submitparameter for project: " + submitParameters)
    /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
    //setResponsePage(classOf[ProjectScreen], submitParameters)
    //    ms.yellowPanel.isModalEnabled = false
    //  target.add(ms.getYellowPanel.modalpanel)
    val url = urlFor(classOf[PreOrderingScreen], submitParameters)
    target.appendJavaScript("window.location='" + url + "';")

  }

  def dosetSubmitParameters(submitParameters: PageParameters): PageParameters = {
    log.info("submitparameter for project is from Report screen ")
    submitParameters.set("isFromFilter", "true")
    submitParameters.set("isReportFilter", "true")
    submitParameters
  }

  override def onInitialize() {
    super.onInitialize()
    ms.tempFltrEnty = PreOrderSelFilterEntity(projektID, assortment, puar.toInt, paramSalesDayFrom, paramSalesDayTo, paramStoreCaptureFrom, paramStoreCaptureTo, stGropName, status,status1, execId)
    ms.rootPageParameters.set("srchClick", "true")
    
  } //end of onInitialize

  /**
   * Start Form processing via Ajax ... .
   * be sure that all FormComponents are already added to the form!!!
   */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
} // end of DSDOrdFilterPanel  class 
