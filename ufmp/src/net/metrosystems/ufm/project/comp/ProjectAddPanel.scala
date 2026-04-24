package net.metrosystems.ufm.project.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.seqAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.project.entity.ProjectEntity
import net.metrosystems.ufm.project.ProjectValidation
import java.util.Date
import scala.collection.mutable.HashMap
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.ufm.project.entity.ProjectOperations
import java.sql.SQLException
import net.metrosystems.ufm.common.masterdata.EksgVo
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.ufm.project.ProjectScreen
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.project.ProjectScreen
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.base.web.component.textfield.MSRichCurrTextField
import org.apache.wicket.model.IModel
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.component.textfield.CurrencyPatternFieldValidator
import org.apache.wicket.markup.html.panel.FeedbackPanel
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.markup.repeater.Item
@serializable
class ProjectAddPanel(id: String, var modalEnty: ProjectEntity, ms: ProjectScreen, var launch_mode: String, window: MSModalWindow) extends Panel(id) {
  //val ms = parent.getMainpage

  //val validation = new ProjectValidation(ms)
  val operation = new ProjectOperations(ms)

  var tempEnty = UFMUtils.deepCopy(modalEnty)

  val puarList = ListBuffer[Int]()

  launch_mode match {
    case ms.MODE_NEW => {
      /*UFM-704 MCC DE UFM | new assortemnt - filter criteria "valid to" initial value makes no sense*/
     tempEnty_=(ProjectEntity(null, 0, null, DateUtil.getNextDayDate(), null, 0, RootApp.vl, true, 0, false, false,null,null,null,null,false,false,false,tempEnty.moqPercentage,tempEnty.AUTOEXP_PORT1_STATUS,tempEnty.AUTOEXP_PORT2_STATUS)); tempEnty.isActiveSl_=( true)
      
    }
    case ms.MODE_COPY => {
     val diffDays = DateUtil.daysBetween(tempEnty.validFrom, tempEnty.validUntil)
      val proName = tempEnty.proName + " Copy"
      val validFrom = if (DateUtil.isPastDate(tempEnty.validUntil)) DateUtil.getNextDayDate() else DateUtil.getNextDayDate(tempEnty.validUntil)
      val validUntil = DateUtil.getShiftedDay(validFrom, diffDays)
      tempEnty = ProjectEntity(proName, tempEnty.puar, validUntil, validFrom, tempEnty.status, tempEnty.proId, tempEnty.proVl, true, tempEnty.proType, tempEnty.isSplitAllowed, tempEnty.isMDLSExpAllow4Puar,tempEnty.portTime1,tempEnty.portTime2,tempEnty.assorCOT1,tempEnty.assorCOT2,tempEnty.isAutoExpAllowed,false, false,tempEnty.moqPercentage,tempEnty.AUTOEXP_PORT1_STATUS,tempEnty.AUTOEXP_PORT2_STATUS)
    }
    case _ => log.info("Launching mode is : " + launch_mode)
  }

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList = ms.assrtdbList
  val proTypes = List(RootAppConstants.PRO_BBXD, RootAppConstants.PRO_BBXDAUTO, RootAppConstants.PRO_STAS, RootAppConstants.PRO_BBXDDSD, RootAppConstants.PRO_DSD)//18.1.000 DSD via buyers Demand NEW ASSORTMENT TYPE's

  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /** Prepare the PUAR List */
  // assrtdbList.map(a => puarList.append(a.puar))
  ms.allPuarList.map(vo => puarList.append(vo.eksg))

  var isProNameEnable = false
  var isPushThroughForStasEnable =true
  var isPuarEnable = false
  var isVFEnable = false
  var isVTEnable = false
  var isHAEnable = false
  var isProTypeEnable = false
  var isSpAwd = true
  var cotEnable=true
  var assorcotEnable=true
    var isAutoExp = true
    var moqEnable=true

  setFieldEnableStatus(launch_mode)

  val form = new Form("AddProForm")
  this add (form)
  form.setOutputMarkupId(true)

  val proMSCSettings = (MSCompSettings(() => true, () => isProNameEnable))
  val proName = MSRichGenTextField("proName", VarModel(tempEnty.proName, tempEnty.proName_=), classOf[String], form)(proMSCSettings)

  val puarMSCSettings = (MSCompSettings(() => true, () => isPuarEnable))
  val puar = MSDropDownChoice("puar", VarModel(tempEnty.puar, tempEnty.puar_=), puarList.distinct.toList, form, false)(puarMSCSettings)
  form.add(puar)

  val vfMSCSettings = (MSCompSettings(() => true, () => isVFEnable))
  val validFrom = MSRichDateTextField("validFrom", VarModel(tempEnty.validFrom, tempEnty.validFrom_=), form)(vfMSCSettings)
  validFrom.setOutputMarkupId(true)
  
  val cot1MSCSettings = (MSCompSettings(() => true, () => cotEnable))
   
  val portTime1 = MSRichGenTextField("cotTime1", VarModel(tempEnty.portTime1, tempEnty.portTime1_=), classOf[String], form)(cot1MSCSettings)

  val cot2MSCSettings = (MSCompSettings(() => true, () =>cotEnable))
  val portTime2 = MSRichGenTextField("cotTime2", VarModel(tempEnty.portTime2, tempEnty.portTime2_=), classOf[String], form)(cot2MSCSettings)
 
  val assorcot1MSCSettings = (MSCompSettings(() => true, () => assorcotEnable))
  val ascotTime1 = MSRichGenTextField("ascotTime1", VarModel(tempEnty.assorCOT1, tempEnty.assorCOT1_=), classOf[String], form)(assorcot1MSCSettings)
  
  val assorcot2MSCSettings = (MSCompSettings(() => true, () => assorcotEnable))
  val ascotTime2 = MSRichGenTextField("ascotTime2", VarModel(tempEnty.assorCOT2, tempEnty.assorCOT2_=), classOf[String], form)(assorcot2MSCSettings)
  
  

  val vtMSCSettings = (MSCompSettings(() => true, () => isVTEnable))
  val validUntil = MSRichDateTextField("validUntil", VarModel(tempEnty.validUntil, tempEnty.validUntil_=), form)(vtMSCSettings)
  validUntil.setOutputMarkupId(true)

  val activeSl = MSLabel("activeSl", VarModel("SL" + RootApp.vl), form)

  val isActiveSl = MSCheckBox("isActiveSl", VarModel(tempEnty.isActiveSl, tempEnty.isActiveSl_=), form)
  isActiveSl.setOutputMarkupId(true)

  val appMSCSettings = (MSCompSettings(() => true, () => isHAEnable))
  val isApproval = MSCheckBox("isApproval", VarModel(tempEnty.holApproval, tempEnty.holApproval_=), form)(appMSCSettings)

  val isSpAllowedMSCSettings = (MSCompSettings(() => true, () => isSpAwd))
  val isSplitAllowed = MSCheckBox("isSplitAllowed", VarModel(tempEnty.isSplitAllowed, tempEnty.isSplitAllowed_=), form)(isSpAllowedMSCSettings)
 val isAutoExportMSCSettings = (MSCompSettings(() => true, () => isAutoExp))
  val isAutoExport = MSCheckBox("isAutoExport", VarModel(tempEnty.isAutoExpAllowed, tempEnty.isAutoExpAllowed_=), form)(isAutoExportMSCSettings)
  
  val proTypeMSCSettings = (MSCompSettings(() => true, () => isProTypeEnable))
 
  val moqSetting = (MSCompSettings(() => true, () => moqEnable))
 //val moqPercentage = MSRichGenTextField("moqPercent", VarModel(tempEnty.moqPercentage, tempEnty.moqPercentage_=), classOf[Float], form)(moqSetting)
val moqPercentage = MSRichFloatTextField("moqPercent", VarModel(tempEnty.moqPercentage, tempEnty.moqPercentage_=),moqSetting, form)  

val sqsSetting = (MSCompSettings(() => true, () => true))
val sqsAllowed = MSRichFloatTextField("sqsBoxes", VarModel(tempEnty.sqsBoxesAllowed, tempEnty.sqsBoxesAllowed_=),sqsSetting, form)
val sqsMultipleDMS = MSRichFloatTextField("sqsDMS", VarModel(tempEnty.sqsMultipleDMS, tempEnty.sqsMultipleDMS_=),sqsSetting, form)
val sqsMaxSB = MSRichFloatTextField("sqsSB", VarModel(tempEnty.sqsMaxSB, tempEnty.sqsMaxSB_=),sqsSetting, form)
  if(tempEnty.projectType==RootAppConstants.PRO_STAS){
     moqEnable=true
     isPushThroughForStasEnable =true
     moqPercentage.setOutputMarkupId(true)
     moqPercentage.setEnabled(true)
  }
  else
  {
          tempEnty.moqPercentage=0
          moqEnable=false
          isPushThroughForStasEnable = false
          moqPercentage.setOutputMarkupId(true)
          moqPercentage.setEnabled(false)
  }
 
 
  val proType = MSDropDownChoice("proType", VarModel(tempEnty.projectType, tempEnty.projectType_=), proTypes.toList, form, false)(proTypeMSCSettings)   
   proType.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override    def onUpdate(target: AjaxRequestTarget) {
         if(tempEnty.projectType==RootAppConstants.PRO_STAS){
           moqEnable=true
           isPushThroughForStasEnable =true
           moqPercentage.setOutputMarkupId(true)
           moqPercentage.setEnabled(true)
        }
      else
      {
        MSCompSettings(() => true, () => false)
          tempEnty.moqPercentage=0
          moqEnable=false
          tempEnty.isPushThroughAlllowed =false
          isPushThroughForStasEnable =false
          moqPercentage.setVisible(false)
          moqPercentage.setEnabled(false)
          }
        target.add(moqPercentage)
        target.add(isPushThroughForStas)
      }
      
   }
   )
  
  val isPushThroughForStasSettings = (MSCompSettings(() => true, () => isPushThroughForStasEnable))
  val isPushThroughForStas = MSCheckBox("pushThroughForStas", VarModel(tempEnty.isPushThroughAlllowed, tempEnty.isPushThroughAlllowed_=), form)(isPushThroughForStasSettings)
 
  val isWSExport = MSCheckBox("wsexportcheck", VarModel(tempEnty.isWSExport, tempEnty.isWSExport_=), form)(MSCompSettings(() => true, () => (tempEnty.isPushThroughAlllowed && !RootApp.obu_WS_WISH_EXP.equalsIgnoreCase("N"))))
  val puarCot1 = ms.getKeyVal("lpuarTime")+ (if(tempEnty.puarCOT1 != null )  tempEnty.puarCOT1 else "")
  val puarCot2 = ms.getKeyVal("lpuarTime")+( if(tempEnty.puarCOT2 != null )  tempEnty.puarCOT2 else "")
  val puarPort1  =ms.getKeyVal("lpuarTime")+ ( if(tempEnty.puarPortTime1 != null ) tempEnty.puarPortTime1 else "")
  val puarPort2  = ms.getKeyVal("lpuarTime")+ (if(tempEnty.puarPortTime2 != null ) tempEnty.puarPortTime2 else "")
   form.add(new MSLabel("puarCot1", VarModel(puarCot1)))
    form.add(new MSLabel("puarCot2", VarModel(puarCot2)))
     form.add(new MSLabel("puarPort1", VarModel(puarPort1)))
      form.add(new MSLabel("puarPort2", VarModel(puarPort2)))
  
  
  
  form.add(proType)

  /**check the validFrom valid or not */
  validFrom.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (tempEnty.validUntil != null && tempEnty.validFrom != null) {
        checkValidFrom(target)
      }
    }
  }) //End of validFrom From validation

  /**
   * check the validUntil date valid or not
   */
  validUntil.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (tempEnty.validUntil != null && tempEnty.validFrom != null) {
        checkValidUntil(target)
      }
    }
  }) //end of validUntil
  
  proType.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      /*For updating model value, need to maintain the on change behavior*/
    }
  }) //end of project type

  /**
   * Open the model dialog to create a new schedule
   */
  val addProject = MSAjaxLink("Save",
    (target: AjaxRequestTarget) => {
      log.info("Submit entity in project add panel : " + tempEnty + "with Mode : " + launch_mode)
      launch_mode match {
        case ms.MODE_NEW => doAddNewProject(target)
        case ms.MODE_EDIT => doEditProject(target)
        //  case ms.MODE_CHNG_PER => doChangePeriod(target)
        case ms.MODE_COPY => doCopyProject(target)
        case _ => log.debug("Requested launch_mode in ProjectAddPanel is not supported")
      }
    },
    (target: AjaxRequestTarget) => {}, form)

  /** This method is called when submission of  add new project panel. */
  def doAddNewProject(target: AjaxRequestTarget): Unit = {
    tempEnty.isActiveSl = true
    if (ms.validate.checkBeforeSave(tempEnty, launch_mode, target)) {
      try {
        val result = ms.getprojectGlue.newProject(tempEnty)
        if (result._1 == 1) {
         if(ms.ordPanel != null) ms.ordPanel.newProId = result._2
          operation.doRefresh(target)
          ms.showInfoMsg("New Assortment added successfully ", target); window.close(target)
        }
      } catch {
        case e: Exception => {
          log.error(" doAddNewProject() edit failed " ,e)
          ms.showErrorMsg("Add New  Operation Aborted", target)
        }
      }
    }

  }

  /** This method is called when submission of  Edit project panel. */
  def doEditProject(target: AjaxRequestTarget): Unit = {
    if (ms.validate.checkBeforeSave(tempEnty, launch_mode, target)) {
      try {
        val res = ms.getprojectGlue.editProject(tempEnty)
        res._1 match {
          case 0 => ms.validate.generateMsg(res._2, res._3, target)
          case 1 => { operation.doRefresh(target, false, true); ms.showInfoMsg("Edit Assortment Done Successfully.", target); window.close(target) }
          case -1 => log.info("edit project failed :" + res)
          case _ => log.info("No matching condition :" + res)

        }
      } catch {
        case e: Exception => {
          log.error(" doEditProject() edit failed " ,e)
          ms.showErrorMsg("Edit Operation Aborted " + e, target)
        }
      }
    }

  }

  /* def doChangePeriod(target: AjaxRequestTarget): Unit = {
    if (validation.checkBeforeSave(modalEnty, launch_mode, target)) {
      try {
        val res = ms.getprojectGlue.changeProjectPeriod(modalEnty)
        res._1 match {
          case 0 => validation.generateMsg(res._2, res._3, target)
          case 1 => { 
            ms.btnPanel.operation.doRefresh(target) 
            parent.doInitialize 
            ms.showInfoMsg("Change Project period Successfully done.", target) 
            }
          case -1 =>
          case _ => log.info("No matching condition :" + res)
        }
      } catch {
        case sqlE: SQLException => {
          log.error("doChangePeriod operation is failed:" ,sqlE)
          ms.showErrorMsg("Change Period Operation is failed", target)
        }
        case e: Exception => {
          log.error("doChangePeriod operation is failed:" ,e)
          ms.showErrorMsg("Change Period Operation is failed", target)
        }
      }
      window.close(target)

    }
  }*/

  /** This method is called when submission of  copy project panel. */
  def doCopyProject(target: AjaxRequestTarget): Unit = {
    log.debug("CopyProject called......")
    if (ms.validate.checkBeforeSave(tempEnty, launch_mode, target)) {
      try {
        val result = ms.getprojectGlue.checkOrderSchemeForProjectCopy(tempEnty)
        if (result._1 == null) {
          val copysuccess = ms.getprojectGlue.copyProject(tempEnty)
          log.debug(" CopyProject() result:" + result)
          if (copysuccess._1 == null) {
            if(ms.ordPanel != null) ms.ordPanel.newProId = copysuccess._4
            operation.doRefresh(target)
            ms.showInfoMsg("Assortment is successfully Copied!", target)
            ms.validate.generateMsg(copysuccess._2, copysuccess._3, target)
          }
          ms.validate.generateMsg(result._2, result._3, target)
        } else
          ms.showErrorMsg("CopyingAssortment has been failed", target)
        window.close(target)
      } catch {
        case e: Exception => {
          log.error(" doCopyProject() failed " ,e)
          ms.showErrorMsg("doCopyAssortment Aborted " + e, target)
        }
      }
    }
  }

  /**
   * Open the model dialog to edit a schedule
   */
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form ) 

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    tempEnty = tempEnty
    target.add(ms.feedbackPanel)
    window.close(target)
  }

  def setFieldEnableStatus(launch_mode: String) = {
    launch_mode match {
      case ms.MODE_NEW => {
        isProNameEnable = true; isPuarEnable = true; isVFEnable = true; isVTEnable = true; isProTypeEnable = true
      }
      case ms.MODE_EDIT => { isProNameEnable = true; isHAEnable = true; isProTypeEnable = true; isVTEnable = true; isSpAwd = true }
      // case ms.MODE_CHNG_PER => { isVTEnable = true }
      case ms.MODE_COPY => { isProNameEnable = true; isVFEnable = true; isVTEnable = true; isProTypeEnable = true }
      case _ => log.debug("Requested launch_mode in ProjectAddPanel is not supported")
    }
  }

  /**
   * Start Form processing via Ajax ... .
   * be sure that all FormComponents are already added to the form!!!
   */

  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur")

  def checkValidUntil(target: AjaxRequestTarget) = {
    if (launch_mode == ms.MODE_NEW && tempEnty.validUntil.getTime < tempEnty.validFrom.getTime) {
      tempEnty.validUntil = tempEnty.validFrom
    } else if (launch_mode == ms.MODE_EDIT && tempEnty.validUntil.getTime <= tempEnty.validFrom.getTime) {
      if (tempEnty.validFrom.getTime <= DateUtil.today.getTime()) tempEnty.validUntil = DateUtil.today
      else tempEnty.validUntil = tempEnty.validFrom
    } else if (launch_mode == ms.MODE_EDIT && DateUtil.isPastDate(tempEnty.validFrom) && DateUtil.isPastDate(tempEnty.validUntil)) {
      tempEnty.validUntil = DateUtil.today
    } else if (launch_mode == ms.MODE_COPY && tempEnty.validUntil.getTime < tempEnty.validFrom.getTime) {
      tempEnty.validUntil = tempEnty.validFrom
    }
    target.add(validUntil)
  }

  def checkValidFrom(target: AjaxRequestTarget) = {
    if (launch_mode == ms.MODE_NEW && tempEnty.validFrom.getTime <= DateUtil.today.getTime()) {
      tempEnty.validFrom = DateUtil.getNextDayDate(DateUtil.today)
    } else if (launch_mode == ms.MODE_COPY && tempEnty.validFrom.getTime < DateUtil.getNextDayDate(tempEnty.validUntil).getTime()) {
      tempEnty.validFrom = DateUtil.getNextDayDate(tempEnty.validUntil)
    }
    target.add(validFrom)
  }
}//end of ProjectAddPanel