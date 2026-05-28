
package net.metrosystems.ufm.preordering.comp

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
import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
import org.apache.wicket.model.IModel
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.component.textfield.CurrencyPatternFieldValidator
import org.apache.wicket.markup.html.panel.FeedbackPanel
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.ufm.preordering.PreOrderingScreen
import net.metrosystems.ufm.preordering.entity.PreOrderEntity
@serializable
class PreOrderAddPanel(id: String, var modalEnty: PreOrderEntity, ms: PreOrderingScreen, var launch_mode: String, window: MSModalWindow) extends Panel(id) {
   
  var choiceList=List(RootAppConstants.OS,RootAppConstants.FIXED)
  
  var tempEnty = UFMUtils.deepCopy(modalEnty)
  
  lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()
   
  launch_mode match {
    case "NEW" => {
      tempEnty_=(PreOrderEntity(0L, DateUtil.getCurrWeekOftheYear(new Date),"", DateUtil.getNextDayDate(),DateUtil.getNextDayDate(),DateUtil.getNextDayDate(),DateUtil.getNextDayDate() ,"", "","",0))     
    }
   
    case _ => log.info("Launching mode is : " + launch_mode)
  }

  var enty = PreOrderEntity(0L, DateUtil.getCurrWeekOftheYear(new Date), "", DateUtil.getNextDayDate(), DateUtil.getNextDayDate(), DateUtil.getNextDayDate(), DateUtil.getNextDayDate(), "", "", "", 0)
  val puarList = ListBuffer[Int]()
  val form = new Form("AddProForm")

  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  this add (form)

  var modals = new MSModalWindow("modals")
  modals.setOutputMarkupId(true)
  modals.setOutputMarkupPlaceholderTag(true)
  form.add(modals)
  var isProNameEnable = false
  var isPuarEnable = false
  var isVFEnable = false
  var isVTEnable = false
  var isHAEnable = false
  var isProTypeEnable = false
  var isSpAwd = true
  var cotEnable = true
  var assorcotEnable = true
  var isAutoExp = true
  var moqEnable = true
  val proMSCSettings = (MSCompSettings(() => true, () => isProNameEnable))
  val proName = MSRichGenTextField("preDescriptionComp", VarModel(enty.sales_desc, enty.sales_desc_=), classOf[String], form)
  proName.setOutputMarkupId(true)
  proName.setOutputMarkupPlaceholderTag(true)

  proName.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    def onUpdate(target: AjaxRequestTarget): Unit = {     
      ms.removeMsg(target)
      enty.sales_desc_=(enty.sales_desc)  
    }
  })
  val puarMSCSettings = (MSCompSettings(() => true, () => isPuarEnable))
  enty.del_day_calc_type_=("OS")
  val puar = MSDropDownChoice("preorderAccOSComp", VarModel(enty.del_day_calc_type, enty.del_day_calc_type_=), choiceList, form, false)
  puar.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    def onUpdate(target: AjaxRequestTarget): Unit = {  
          ms.removeMsg(target)
      if (enty.del_day_calc_type != null && enty.del_day_calc_type == "FIXED") {
        showFixedDelDayModal(target, modals, enty,true)
      }
      target.add(puar)
    }
  })
    proName.setOutputMarkupId(true)
    proName.setOutputMarkupPlaceholderTag(true)
  form.add(puar)
  /**
   * Open the model window for fixed Delivery
   */
  def showFixedDelDayModal(target: AjaxRequestTarget, modal: MSModalWindow, preOrderingEntity: PreOrderEntity,flag:Boolean) {
    try {
      val modalpanel = new PreOrderStoreFilterPanel(modal.getContentId, modal, ms, preOrderingEntity.store_sales_from, preOrderingEntity.store_sales_to, preOrderingEntity,flag)
      modal.setInitialWidth(700)
      modal.setInitialHeight(500)
      modal.setMinimalHeight(450)
      modal.setMinimalWidth(500)
      modal.setContent(modalpanel)
      modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
        def onClose(target: AjaxRequestTarget) = {
          closeOnSave(preOrderingEntity)
        }
      })
      modal.setAutoSize(true)
      modal.show(target)
    } catch {
      case e: Exception => log.error("failed to storeDelDayModal", e)
    }
  }
  
  def closeOnSave(preOrderingEntity: PreOrderEntity){
     val stLst = preOrderingEntity.fixedstoreDelDays
          val dcLst = preOrderingEntity.fixedPlatformDeldays
           if((stLst == "" && dcLst == "") || (stLst == null && dcLst== null)){   
             var storeDeliverDay = DateUtil.getPriviousDayDate(preOrderingEntity.store_sales_from)
             preOrderingEntity.fixedstoreDelDays =  DateUtil.getDisplayDate(storeDeliverDay)
             var platformDeliverDay = DateUtil.getShiftedDay(storeDeliverDay, actualParamConfig.corrLeadtimeBBXD)
             if(platformDeliverDay.before(DateUtil.getCurrentDate())){
               val currentDate= DateUtil.getCurrentDate()
             preOrderingEntity.fixedPlatformDeldays = DateUtil.getDisplayDate(currentDate)
            }else{
             preOrderingEntity.fixedPlatformDeldays = DateUtil.getDisplayDate(platformDeliverDay)
            }
           }
  }

  val vfMSCSettings = (MSCompSettings(() => true, () => isVFEnable))
  val store_sales_from = MSRichDateTextField("preSalesDateFromComp", VarModel(enty.store_sales_from, enty.store_sales_from_=), form)
    store_sales_from.setOutputMarkupId(true)
store_sales_from.setOutputMarkupPlaceholderTag(true)
  store_sales_from.setOutputMarkupId(true)

  store_sales_from.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    def onUpdate(target: AjaxRequestTarget): Unit = {
      
     
            ms.removeMsg(target)
            if(enty.store_sales_from!=null){
            enty.store_sales_from_=(enty.store_sales_from)
            if (enty.store_sales_from.before(new Date)) {
              enty.store_sales_from_=(new Date)
              enty.store_sales_to_=(enty.store_sales_from)
            enty.store_capture_from_=(enty.store_sales_from)
            enty.store_capture_to_=(enty.store_sales_from)
            }
            
            
            
            if(enty.store_sales_from.after(enty.store_sales_to)){
               enty.store_sales_to_=(enty.store_sales_from)
            }
            if(enty.store_sales_from.before(enty.store_capure_from)){
               enty.store_capture_from_=(enty.store_sales_from)
            }
            
            if(enty.store_sales_from.before(enty.store_capture_to)){
               enty.store_capture_to_=(enty.store_sales_from)
            }
            enty.fixedstoreDelDays = null
            enty.fixedPlatformDeldays=null
             if(enty.del_day_calc_type != null && enty.del_day_calc_type == "FIXED" ){
              closeOnSave(enty)
            }
            
            }
            target.add(store_sales_from)
            target.add(store_sales_to)
            target.add(store_capture_from)
            target.add(store_capture_to)
            
    
           
     
    }
  })
  
  val store_sales_toCSettings = (MSCompSettings(() => true, () => isVFEnable))
  val store_sales_to = MSRichDateTextField("preSalesDateToComp", VarModel(enty.store_sales_to, enty.store_sales_to_=), form)
  store_sales_to.add(new AjaxFormComponentUpdatingBehavior("onchange") {   
    def onUpdate(target: AjaxRequestTarget): Unit = {
                    
            ms.removeMsg(target)
            if(enty.store_sales_to!=null){
            enty.store_sales_to_=(enty.store_sales_to)
            if (enty.store_sales_to.before(enty.store_sales_from)) {
              enty.store_sales_to_=(enty.store_sales_from)
            }
            if (enty.store_sales_to.before(new Date)) {
              enty.store_sales_to_=(enty.store_sales_from)
            }
            /*if (!DateUtil.isSameDay(enty.store_sales_to, new Date))
              enty.store_capture_to_=(DateUtil.getPriviousDayDate(enty.store_sales_to))
            else
              enty.store_capture_to_=(enty.store_sales_to)*/
            enty.fixedstoreDelDays = null
            enty.fixedPlatformDeldays=null
            if(enty.del_day_calc_type != null && enty.del_day_calc_type == "FIXED" ){
              closeOnSave(enty)
            }
            }
            target.add(store_sales_to)
            target.add(store_sales_from)
            target.add(store_capture_from) 
            target.add(store_capture_to)
          
    }
  })
   
store_sales_to.setOutputMarkupPlaceholderTag(true)
  store_sales_to.setOutputMarkupId(true)
  
  val store_capture_from = MSRichDateTextField("preStoreCapturingFromComp", VarModel(enty.store_capure_from, enty.store_capture_from_=), form)
  store_capture_from.setOutputMarkupId(true)
  store_capture_from.setOutputMarkupPlaceholderTag(true)
  store_capture_from.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    
    def onUpdate(target: AjaxRequestTarget): Unit = {
            
            ms.removeMsg(target)
            if(enty.store_capure_from!=null){
            enty.store_capture_from_=(enty.store_capure_from)

            if (enty.store_capure_from.before(new Date)) {
              enty.store_capture_from_=(new Date)
            }

            if (enty.store_capure_from.after(enty.store_sales_from)) {
              enty.store_capture_from_=(enty.store_sales_from)
            }
            
            if (enty.store_capure_from.after(enty.store_capture_to)) {
              enty.store_capture_to_=(enty.store_capure_from)
            }
            }
            target.add(store_capture_from)
            target.add(store_capture_to)
       
    }
  })
  
  val store_capture_toCSettings = (MSCompSettings(() => true, () => isVFEnable))
  val store_capture_to = MSRichDateTextField("preStoreCapturingToComp", VarModel(enty.store_capture_to, enty.store_capture_to_=), form)
  store_capture_to.setOutputMarkupPlaceholderTag(true)
  store_capture_to.setOutputMarkupId(true)
  store_capture_to.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    def onUpdate(target: AjaxRequestTarget): Unit = { 
       

            ms.removeMsg(target)
            if(enty.store_capture_to!=null){
            enty.store_capture_to_=(enty.store_capture_to)

            //  enty.store_sales_to_=(enty.store_sales_to)
            if (enty.store_capture_to.before(enty.store_capure_from)) {
              enty.store_capture_to_=(enty.store_capure_from)
            }

            if (enty.store_capture_to.before(new Date)) {
              enty.store_capture_to_=(new Date)
            }

            if (enty.store_capture_to.after(enty.store_sales_to)) {
              //enty.store_capture_to_=(enty.store_capure_from)
              enty.store_capture_to_=(DateUtil.getPriviousDayDate(enty.store_sales_to)) //(DateUtil.getPre(new Date))
            }
            }
            target.add(store_capture_to)

              
    }
  })
  
  val puarCot1 = ms.getKeyVal("lpuarTime")+ ("")
  
   form.add(new MSLabel("puarCot1", VarModel("cot:00:00")))
  val cot1MSCSettings = (MSCompSettings(() => true, () => cotEnable))
  
   
  val portTime1 = MSRichGenTextField("preCOTComp", VarModel(enty.cot, enty.cot_=), classOf[String], form)
    portTime1.setOutputMarkupId(true)
portTime1.setOutputMarkupPlaceholderTag(true)

  
  
   portTime1.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    def onUpdate(target: AjaxRequestTarget): Unit = {
          ms.removeMsg(target)
      enty.cot_=(enty.cot)
     
      
    }
  })
  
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

  /**
   * Open the model dialog to create a new schedule
   */
  val addProject = MSAjaxLink("Save",
    (target: AjaxRequestTarget) => {
      log.info("Submit entity in project add panel : " + tempEnty + "with Mode : " + launch_mode)
      launch_mode match {
        case "NEW" => doAddNewProject(target)
        case _ => log.debug("Requested launch_mode in ProjectAddPanel is not supported")
      }
    },
    (target: AjaxRequestTarget) => {}, form)

  /** This method is called when submission of  add new project panel. */
  def doAddNewProject(target: AjaxRequestTarget): Unit = {
    if (ms.validate.checkBeforeSave(enty,  target)) {
      try {
        val result = ms.preGlue.newProject(enty)
          ms.doRefresh(target)//operation.doRefreshProject(target)
           ms.showInfoMsg("New Project defination added successfully ", target);
          window.close(target)
        if (result == 1) {
         if(ms.ordPanel != null) 
          ms.doRefresh(target)       
        }
      } catch {
        case e: Exception => {
          log.error(" doAddNewProject() edit failed " ,e)
          ms.showErrorMsg("Add New  Operation Aborted", target)
        }
      }
    }

  } 
}