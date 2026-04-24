package net.metrosystems.ufm.preordering.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap, LinkedHashMap }
import scala.math.round
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.model.IModel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.util.StateChangeType
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.util.DateUtil
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import net.metrosystems.base.web.component.textfield.MSRichCurrTextField
import net.metrosystems.ufm.project.entity.ProjectEntity
import net.metrosystems.ufm.project.ProjectScreen
import org.apache.wicket.Component
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.behavior.AttributeAppender
import scala.util.control.Breaks
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import org.apache.wicket.markup.head.IHeaderResponse
import net.metrosystems.base.web.component.wmc.AssortWMC
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.markup.head.OnLoadHeaderItem
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.stockassignment.entity.StockAssignParamEntity
import net.metrosystems.ufm.preordering.entity.PreOrderSelFilterEntity
import net.metrosystems.ufm.preordering.PreOrderingScreen
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import net.metrosystems.ufm.orderimport.entity.OIHolidayEntity
import net.metrosystems.base.web.component.image.TrafficLight
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.util.DateUtil
import java.sql.Timestamp
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.component.wmc.MessageWmc
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.ufm.orderimport.entity.OIFilterEntity
import net.metrosystems.ufm.orderimport.entity.OIEntity
import net.metrosystems.ufm.orderimport.OIScreen
import net.metrosystems.ufm.orderimport.entity.OICUDGlue
import net.metrosystems.ufm.orderimport.entity.OIReadGlue
import net.metrosystems.ufm.orderimport.entity.OIInfoEntity
import net.metrosystems.ufm.orderimport.entity.OIHolidayEntity
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.OMFilterPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.basic.Label
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import scala.collection.mutable.ListBuffer
import scala.collection.JavaConversions._
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.web.component.wmc.RowWMC
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.EmptyPanel
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.base.web.session.RootSession
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.request.resource.ContextRelativeResource
import org.apache.wicket.markup.html.image.Image
import net.metrosystems.ufm.preordering.entity.PreOrderEntity
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import org.apache.wicket.model.IModel
import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
import org.apache.wicket.markup.html.link.Link
import net.metrosystems.base.web.component.util.{ MSCompSettings, MSCompVisibility }
import net.metrosystems.base.web.component.link.{ MSLink, MSAjaxLink }

class PreOrderPanel(id: String, var proList: List[PreOrderEntity], ms: PreOrderingScreen) extends Panel(id) {

  val session = getSession().asInstanceOf[RootSession]
  val assrtdbList = session.userAssortmentsWthAllStatus
  val allPuarList = session.getAllEksg
  lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()
  val form = new Form("form")
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)
  var masterList: ListBuffer[PreOrderEntity] = new ListBuffer[PreOrderEntity]()
  var tempList = ListBuffer[PreOrderEntity]()
  artListSorting(proList)
  def artListSorting(lst: List[PreOrderEntity]) {
    val prePreOrderIds = lst.filter { ele => ele.status.equalsIgnoreCase(RootAppConstants.PREPARE) }.sortWith((a, b) => a.preOrderId > b.preOrderId)
    val pubPreOrderIds = lst.filter { ele => ele.status.equalsIgnoreCase(RootAppConstants.PUBLISH) }.sortWith((a, b) => a.preOrderId > b.preOrderId)
    masterList.clear()
    masterList.++=(prePreOrderIds)
    masterList.++=(pubPreOrderIds)
  }
  val mainwmc = new WebMarkupContainer("wmc")
  mainwmc.setOutputMarkupId(true)
  form.add(mainwmc)
  var modals = new MSModalWindow("modals")
  modals.setOutputMarkupId(true)
  modals.setOutputMarkupPlaceholderTag(true)
  form.add(modals)

  var choiceList = List(RootAppConstants.OS, RootAppConstants.FIXED)
  var pageSize = 10

  var selectedRow: PreOrderEntity = null

  var ldv = new ListDataProvider[PreOrderEntity](masterList)
  var isAllSelected = false
  def checkIsSelectedRow = proList.filter(_.isSelectedRow).foreach(_.isSelectedRow_=(false))

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("PrefromLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("PretoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("PrefromCLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("PretoCLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("preCOTLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("precwLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("preArtDescLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("preIdLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("preStatusLnk", linkMap)

  val headCheck = MSAjaxCheckBox("headcheck", VarModel(isAllSelected, (bool: Boolean) =>
    {
      isAllSelected_=(bool); masterList.filter(ele => ele.status.equals(RootAppConstants.PREPARE) ) foreach (_.selected_=(isAllSelected))

    }), (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    masterList.filter { ele => ele.status.equals(RootAppConstants.PREPARE) && isValidDate(ele) }.foreach(_.selected_=(isAllSelected))
    if (masterList.filter { ele => ele.status.equals(RootAppConstants.PREPARE) }.isEmpty) {
      ms.buttonPanel.setButtonStatus(RootAppConstants.PUBLISH)
      target.add(ms.buttonPanel)
      target.add(mainwmc)
    } else {
      ms.buttonPanel.setButtonStatus(RootAppConstants.SELECT)
      target.add(ms.buttonPanel)
      target.add(mainwmc)
    }
    
    if(!isAllSelected){
      ms.buttonPanel.setButtonStatus(RootAppConstants.PREPARE)
      target.add(ms.buttonPanel)
      target.add(mainwmc)
      
    }

  }, mainwmc)
  
  
  def isValidDate(supRsltEnty:PreOrderEntity):Boolean={
  var flag=   if(supRsltEnty.store_capture_to.before(new Date)) {
          if (!DateUtil.isSameDay(supRsltEnty.store_capture_to, new Date)){
           true
          }
          else
          {
           if( DateUtil.isCotTimeReached4xportDSD(supRsltEnty.cot)){
             supRsltEnty.selected_=(false)
             true
           }
           else{
            false 
           }
          }     
        } else false
    ! flag
    
  }

  val stockDcDataView = new DataView[PreOrderEntity]("storeList", ldv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(entity: Item[PreOrderEntity]) {
      //Reassign the page size, if user changes the page size 
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.
      val rowWmc = new RowWMC("wmc2", entity)
      rowWmc.setOutputMarkupId(true)
      val supRsltEnty = entity.getModelObject()
      if (supRsltEnty.cot == null) supRsltEnty.cot = ""
      MSAjaxCheckBox("check", VarModel(supRsltEnty.selected, supRsltEnty.selected_=), (target: AjaxRequestTarget) => {
        ms.removeMsg(target)
        if (supRsltEnty.status.equals(RootAppConstants.PUBLISH)) {
          supRsltEnty.selected_=(false)
          ms.buttonPanel.setButtonStatus(RootAppConstants.PUBLISH)
          target.add(ms.buttonPanel)
        } else if (masterList.filter { art =>art.selected }.length==0) {
          ms.buttonPanel.setButtonStatus(RootAppConstants.PREPARE)
          target.add(ms.buttonPanel)
        } else if (supRsltEnty.store_capture_to.before(new Date)) {
          if (!DateUtil.isSameDay(supRsltEnty.store_capture_to, new Date)){
            ms.buttonPanel.setButtonStatus(RootAppConstants.EXPIRECAP)
            supRsltEnty.selected_=(false)
          }
          else
          {
           if( DateUtil.isCotTimeReached4xportDSD(supRsltEnty.cot)){
              ms.buttonPanel.isPublishEnable=false
              ms.buttonPanel.enableDelProjStatus=true
              supRsltEnty.selected_=(false)
           }
           else{
             ms.buttonPanel.isPublishEnable=true
              ms.buttonPanel.enableDelProjStatus=true
           }
          
          }
            
           
          target.add(ms.buttonPanel)
        } else {
          ms.buttonPanel.setButtonStatus(RootAppConstants.SELECT)
          target.add(ms.buttonPanel)
        }
        
        if(masterList.filter { art =>art.selected }.length==0){
          
          ms.buttonPanel.setButtonStatus(RootAppConstants.PREPARE)
          target.add(ms.buttonPanel)
          
        }else{
          ms.buttonPanel.setButtonStatus(RootAppConstants.SELECT)
          target.add(ms.buttonPanel)
          
        }
      }, rowWmc)(MSCompSettings(() => true, () => supRsltEnty.isEnable))
      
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
      

      var salesFromDelDate = MSRichDateTextField("salesFromDelDatetxt", VarModel(supRsltEnty.store_sales_from, supRsltEnty.store_sales_from_=))(MSCompSettings(() => linkMap.get("PrefromLnk").get.isVisible, () => supRsltEnty.isEnable))

      var salesToDelDate = MSRichDateTextField("salesToDelDatetxt", VarModel(supRsltEnty.store_sales_to, supRsltEnty.store_sales_to_=))(MSCompSettings(() => linkMap.get("PretoLnk").get.isVisible, () => supRsltEnty.isEnable))

      var storeFromDelDate = MSRichDateTextField("storeFromDelDatetxt", VarModel(supRsltEnty.store_capure_from, supRsltEnty.store_capture_from_=))(MSCompSettings(() => linkMap.get("PrefromCLnk").get.isVisible, () => supRsltEnty.isEnable))

      var storeToDelDate = MSRichDateTextField("storeToDelDatetxt", VarModel(supRsltEnty.store_capture_to, supRsltEnty.store_capture_to_=))(MSCompSettings(() => linkMap.get("PretoCLnk").get.isVisible, () => supRsltEnty.isEnable))
      val oldsalesFromDelDate = VarModel(salesFromDelDate.getModel.getObject).getPreviousObject
      salesFromDelDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          if (supRsltEnty.store_sales_from != null) {
            ms.removeMsg(target)
            supRsltEnty.store_sales_from_=(supRsltEnty.store_sales_from)
            if (supRsltEnty.store_sales_from.before(new Date)) {
              supRsltEnty.store_sales_from_=(new Date)
              supRsltEnty.store_sales_to_=(supRsltEnty.store_sales_from)
            supRsltEnty.store_capture_from_=(supRsltEnty.store_sales_from)
            supRsltEnty.store_capture_to_=(supRsltEnty.store_sales_from)
            }
                     
            if(supRsltEnty.store_sales_from.after(supRsltEnty.store_sales_to)){
               supRsltEnty.store_sales_to_=(supRsltEnty.store_sales_from)
            }
            if(supRsltEnty.store_sales_from.before(supRsltEnty.store_capure_from)){
               supRsltEnty.store_capture_from_=(supRsltEnty.store_sales_from)
            }
            
            if(supRsltEnty.store_sales_from.before(supRsltEnty.store_capture_to)){
               supRsltEnty.store_capture_to_=(supRsltEnty.store_sales_from)
            }
            
            supRsltEnty.fixedstoreDelDays = null
            supRsltEnty.fixedPlatformDeldays = null
            if(supRsltEnty.del_day_calc_type != null && supRsltEnty.del_day_calc_type == "FIXED" ){
              closeOnSave(supRsltEnty)
            }
            
            target.add(salesFromDelDate)
            target.add(salesToDelDate)
            target.add(storeFromDelDate)
            target.add(storeToDelDate)
             ms.buttonPanel.isRefreshEnable = true
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)
          }else {
            val msg = ms.getKeyVal("preSalesFromMand")
            ms.showErrorMsg(msg, target)
            ms.buttonPanel.isRefreshEnable = true
            ms.buttonPanel.enableEditProjStatus = false
            target.add(ms.buttonPanel)
          }
        }
      })
      rowWmc.add(salesFromDelDate)

      val oldsalesToDelDate = VarModel(salesToDelDate.getModel.getObject).getPreviousObject
      salesToDelDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          if (supRsltEnty.store_sales_to != null) {
            ms.removeMsg(target)
            supRsltEnty.store_sales_to_=(supRsltEnty.store_sales_to)
            if (supRsltEnty.store_sales_to.before(supRsltEnty.store_sales_from)) {
              supRsltEnty.store_sales_to_=(supRsltEnty.store_sales_from)
            }
            if (supRsltEnty.store_sales_to.before(new Date)) {
              supRsltEnty.store_sales_to_=(supRsltEnty.store_sales_from)
            }   
            if (supRsltEnty.store_capture_to.after(supRsltEnty.store_sales_to)) {
              //enty.store_capture_to_=(enty.store_capure_from)
              supRsltEnty.store_capture_to_=(DateUtil.getPriviousDayDate(supRsltEnty.store_sales_to)) //(DateUtil.getPre(new Date))
            }
            /*if (!DateUtil.isSameDay(supRsltEnty.store_sales_to, new Date))
              supRsltEnty.store_capture_to_=(DateUtil.getPriviousDayDate(supRsltEnty.store_sales_to))
            else
              supRsltEnty.store_capture_to_=(supRsltEnty.store_sales_to)*/
            supRsltEnty.fixedstoreDelDays = null
            supRsltEnty.fixedPlatformDeldays = null
            if(supRsltEnty.del_day_calc_type != null && supRsltEnty.del_day_calc_type == "FIXED" ){
              closeOnSave(supRsltEnty)
            }
            
            target.add(salesFromDelDate)
            target.add(salesToDelDate)
            target.add(storeFromDelDate)
            target.add(storeToDelDate)
             ms.buttonPanel.isRefreshEnable = true
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)
          }else {
            val msg = ms.getKeyVal("preSalesToMand")
            ms.showErrorMsg(msg, target)
            ms.buttonPanel.isRefreshEnable = true
            ms.buttonPanel.enableEditProjStatus = false
           target.add(ms.buttonPanel)
          }   
        }
      })
      rowWmc.add(salesToDelDate)

      val oldstoreFromDelDate = VarModel(storeFromDelDate.getModel.getObject).getPreviousObject
      rowWmc.add(storeFromDelDate) //osCalDelDaybodytxt
      storeFromDelDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {

          if (supRsltEnty.store_capure_from != null) {
            ms.removeMsg(target)
            supRsltEnty.store_capture_from_=(supRsltEnty.store_capure_from)

            if (supRsltEnty.store_capure_from.before(new Date)) {
              supRsltEnty.store_capture_from_=(new Date)
            }

            if (supRsltEnty.store_capure_from.after(supRsltEnty.store_sales_from)) {
              supRsltEnty.store_capture_from_=(supRsltEnty.store_sales_from)
            }
                     
            if (supRsltEnty.store_capure_from.after(supRsltEnty.store_capture_to)) {
              supRsltEnty.store_capture_to_=(supRsltEnty.store_capure_from)
            }
            

            target.add(storeFromDelDate)
            target.add(storeToDelDate)
            ms.buttonPanel.isRefreshEnable = true
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)
          }else {
            val msg = ms.getKeyVal("preStoreFromMand")
            ms.showErrorMsg(msg, target)
            ms.buttonPanel.isRefreshEnable = true
            ms.buttonPanel.enableEditProjStatus = false
            target.add(ms.buttonPanel)
          }
        }
      })

      val oldstoreToDelDate = VarModel(storeToDelDate.getModel.getObject).getPreviousObject
      rowWmc.add(storeToDelDate)
      storeToDelDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {

          if (supRsltEnty.store_capture_to != null) {

            ms.removeMsg(target)
            supRsltEnty.store_capture_to_=(supRsltEnty.store_capture_to)

            //  enty.store_sales_to_=(enty.store_sales_to)
            if (supRsltEnty.store_capture_to.before(supRsltEnty.store_capure_from)) {
              supRsltEnty.store_capture_to_=(supRsltEnty.store_capure_from)
            }

            if (supRsltEnty.store_capture_to.before(new Date)) {
              supRsltEnty.store_capture_to_=(new Date)
            }

            if (supRsltEnty.store_capture_to.after(supRsltEnty.store_sales_to)) {
              //enty.store_capture_to_=(enty.store_capure_from)
              supRsltEnty.store_capture_to_=(DateUtil.getPriviousDayDate(supRsltEnty.store_sales_to)) //(DateUtil.getPre(new Date))
            }

            target.add(storeToDelDate)
             ms.buttonPanel.isRefreshEnable = true
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)
          }else {
            val msg = ms.getKeyVal("preStoreToMand")
            ms.showErrorMsg(msg, target)
            ms.buttonPanel.isRefreshEnable = true
            ms.buttonPanel.enableEditProjStatus = false
             target.add(ms.buttonPanel)
          }     
        }
      })

      rowWmc add (MSLabel("number", VarModel(supRsltEnty.curr_weak.toString())))(MSCompSettings(() => linkMap.get("precwLnk").get.isVisible, () => supRsltEnty.isEnable))

      val assorcot2MSCSettings = (MSCompSettings(() => linkMap.get("preCOTLnk").get.isVisible, () => true))
      val ascotTime2 = MSRichGenTextField("cot", VarModel(supRsltEnty.cot.toString, supRsltEnty.cot_=), classOf[String], rowWmc)((MSCompSettings(() => linkMap.get("preCOTLnk").get.isVisible, () => supRsltEnty.isEnable)))

      ascotTime2.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {

          ms.removeMsg(target)
          
          if (supRsltEnty.cot == null || supRsltEnty.cot.trim().equals("")) {
            supRsltEnty.cot = "23:59"
          }
          
          if (supRsltEnty.cot != null && !supRsltEnty.cot.equals("")) {
            if (ms.validate.isValidTime(supRsltEnty.cot.toString).length() == 0) {
              ms.buttonPanel.isRefreshEnable = true
              ms.buttonPanel.enableEditProjStatus = true
            } else {
              val msg = ms.getKeyVal("validTimeFormat")
              ms.showErrorMsg(msg, target)
              ms.buttonPanel.isRefreshEnable = true
              ms.buttonPanel.enableEditProjStatus = false
              ms.buttonPanel.isPublishEnable = false

            }
          } else {
            val msg = ms.getKeyVal("validTimeFormat")
            ms.showErrorMsg(msg, target)
            ms.buttonPanel.isRefreshEnable = true
            ms.buttonPanel.enableEditProjStatus = false

          }

          target.add(ms.buttonPanel)
        }
      })

      rowWmc add (MSLabel("description", VarModel(supRsltEnty.sales_desc)).setVisible(linkMap.get("preArtDescLnk").get.isVisible))
   
       /**
       * Open the model window for fixed Delivery
       */
      def showFixedDelDayModal(target: AjaxRequestTarget, modal: MSModalWindow, preOrderingEntity: PreOrderEntity, disable: Boolean) {
        try {

          val modalpanel = new PreOrderStoreFilterPanel(modal.getContentId, modal, ms, preOrderingEntity.store_sales_from, preOrderingEntity.store_sales_to, preOrderingEntity, disable)
          modal.setInitialWidth(700)
          modal.setInitialHeight(500)
          modal.setMinimalHeight(450)
          modal.setMinimalWidth(500)
          modal.setContent(modalpanel)
          modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
            def onClose(target: AjaxRequestTarget) = {}
          })
          modal.setAutoSize(true)
          modal.show(target)
        } catch {
          case e: Exception => log.error("failed to storeDelDayModal", e)
        }
      }
      
      
       /*To view the fixed delivery days list*/
      val fixedViewImgOnClick = (target: AjaxRequestTarget) => {
        log.debug("Do show Fixed Deliver day list")
       
        if (supRsltEnty.del_day_calc_type != null && supRsltEnty.del_day_calc_type == "FIXED" && supRsltEnty.status.equalsIgnoreCase("Prep")) {
          showFixedDelDayModal(target, modals, supRsltEnty, true)
        }
        if(supRsltEnty.del_day_calc_type != null && supRsltEnty.del_day_calc_type == "FIXED" && supRsltEnty.status.equalsIgnoreCase("pub")){
          showFixedDelDayModal(target, modals, supRsltEnty, false)
        }
       
        // target.appendJavaScript("$('#pageListView').find('.selected').removeClass('selected');$(this).closest('tr').addClass('selected');")
      } //end of onClick
      val fixedViewError = (target: AjaxRequestTarget) => { log.debug("Do show store view,  throws an Error.") }
      var displayfixedDays = false
      if (supRsltEnty.del_day_calc_type != null && supRsltEnty.del_day_calc_type.equalsIgnoreCase("FIXED")) {
        displayfixedDays = true
      }
      
      var fixedViewimg = MSAjaxLink("fixedListView", fixedViewImgOnClick, fixedViewError)((MSCompSettings(() => true, () => displayfixedDays)))
      rowWmc.add(fixedViewimg)
      
      val puarMSCSettings = (MSCompSettings(() => true, () => true))
      val puar = MSDropDownChoice("orderedOs", VarModel(supRsltEnty.del_day_calc_type, supRsltEnty.del_day_calc_type_=), choiceList, rowWmc, false)((MSCompSettings(() => true, () => supRsltEnty.isEnable)))
      puar.setNullValid(false)
      rowWmc.add(puar)

      puar.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.removeMsg(target)
          if (supRsltEnty.del_day_calc_type != null && supRsltEnty.del_day_calc_type == "FIXED") {
            //showFixedDelDayModal(target, modals, supRsltEnty, true)
            displayfixedDays = true          
            closeOnSave(supRsltEnty)
          }else{
             displayfixedDays = false    
          }
          target.add(fixedViewimg)
          target.add(puar)
          ms.buttonPanel.isRefreshEnable = true
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)
        }
      })
     

     

      val ordQtyImgOnClick = (target: AjaxRequestTarget) => {
        ms.showArtView = true
        ms.showData = false
        selectedRow = entity.getModelObject()
        checkIsSelectedRow
        selectedRow.isSelectedRow_=(true)
        ms.selectedRow = selectedRow
        ms.getAVGProjectEntities()
        ms.getArtPanel()
        ms.buttonPanel.isRefreshEnable = true
        ms.buttonPanel.isPublishEnable = true
        ms.img.setVisible(false)
        target.add(ms.buttonPanel.newProj)
        target.add(ms.buttonPanel.newProjDisable)
        target.add(ms.buttonPanel.wmc)
        target.add(ms.showDataWmc)
        target.add(ms.stWmc)
        ms.doArtRefresh(target)
        ms.removeMsg(target)
        log.debug("Do show store view")

      }

      rowWmc add (MSLabel("status", VarModel(supRsltEnty.status.toString())).setVisible(linkMap.get("preStatusLnk").get.isVisible))

      val ordQtyImgOnError = (target: AjaxRequestTarget) => { log.debug("Do show store view,  throws an Error.") }
      var repLnk = MSAjaxLink("idlink", ordQtyImgOnClick, ordQtyImgOnError)
      repLnk.add(MSLabel("id", VarModel(supRsltEnty.preOrderId.toString())))
      repLnk.add(new AjaxEventBehavior("onmouseout") {
        def onEvent(target: AjaxRequestTarget) {

        }
      })
      repLnk.setOutputMarkupId(true)
      repLnk.setOutputMarkupPlaceholderTag(true)
      rowWmc.add(repLnk.setVisible(linkMap.get("preIdLnk").get.isVisible))

      entity add rowWmc
    }
  }

  stockDcDataView.setOutputMarkupId(true)
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  stockDcDataView.setItemsPerPage(pageSize)
  mainwmc.add(stockDcDataView)
  mainwmc.add(new TableClickSelectionBehavior("#pageListView"))
  mainwmc.add(new TableHighlightBehavior("#pageListView"))
  ms.buttonPanel.enableAddProjStatus = true
  /** Adding the supplier list pager */
  var supListPager = new MSPagingNavigatorWithSizeControl("pager", stockDcDataView, linkMap.values.toList, true,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      //doInitialize
      mainwmc.add(stockDcDataView)
      form.add(mainwmc)
      target add form
    } //end of onAjaxEvent 
  };

  supListPager.colSelectLnk.setVisibilityAllowed(true)
  mainwmc.add(supListPager)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true

    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /** Clear and append the existing mainPage list to temp list*/
        tempList.clear(); tempList.appendAll(masterList); masterList.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/

        var sortingAlg = this.getId() match {
          /*artNR number sorting*/
          case ("PrefromLnk") if ascendingSort => (a1: PreOrderEntity, a2: PreOrderEntity) => a1.store_sales_from.after(a2.store_sales_from)
          case ("PrefromLnk") => (a1: PreOrderEntity, a2: PreOrderEntity) => a2.store_sales_from.after(a1.store_sales_from)
          /*var number sorting*/
          case ("PretoLnk") if ascendingSort => (a1: PreOrderEntity, a2: PreOrderEntity) => a1.store_sales_to.after(a2.store_sales_to)
          case ("PretoLnk") => (a1: PreOrderEntity, a2: PreOrderEntity) => a2.store_sales_to.after(a1.store_sales_to)
          /*artNR number sorting*/
          case ("PrefromCLnk") if ascendingSort => (a1: PreOrderEntity, a2: PreOrderEntity) => a1.store_capure_from.after(a2.store_capure_from)
          case ("PrefromCLnk") => (a1: PreOrderEntity, a2: PreOrderEntity) => a2.store_capure_from.after(a1.store_capure_from)
          /*var number sorting*/
          case ("PretoCLnk") if ascendingSort => (a1: PreOrderEntity, a2: PreOrderEntity) => a1.store_capture_to.after(a2.store_capture_to)
          case ("PretoCLnk") => (a1: PreOrderEntity, a2: PreOrderEntity) => a2.store_capture_to.after(a1.store_capture_to)
          case ("preCOTLnk") if ascendingSort => (a1: PreOrderEntity, a2: PreOrderEntity) => {
            if (a1.cot == null) false
            if (a2.cot == null) true

            if (a1.cot == null) true else if (a2.cot == null) false
            else if (a1.cot < a2.cot) true
            else false
          }
          case ("preCOTLnk") => (a1: PreOrderEntity, a2: PreOrderEntity) => {
            if (a1.cot == null) false
            else if (a2.cot == null) true
            else if (a1.cot > a2.cot) true
            else false
          }

          case ("preArtDescLnk") if ascendingSort => (a1: PreOrderEntity, a2: PreOrderEntity) => if (a1.sales_desc < a2.sales_desc) true else false
          case ("preArtDescLnk") => (a1: PreOrderEntity, a2: PreOrderEntity) => if (a1.sales_desc > a2.sales_desc) true else false

          case ("precwLnk") if ascendingSort => (a1: PreOrderEntity, a2: PreOrderEntity) => if (a1.curr_weak < a2.curr_weak) true else false
          case ("precwLnk") => (a1: PreOrderEntity, a2: PreOrderEntity) => if (a1.curr_weak > a2.curr_weak) true else false
          case ("preIdLnk") if ascendingSort => (a1: PreOrderEntity, a2: PreOrderEntity) => if (a1.preOrderId < a2.preOrderId) true else false
          case ("preIdLnk") => (a1: PreOrderEntity, a2: PreOrderEntity) => if (a1.preOrderId > a2.preOrderId) true else false

          case ("preStatusLnk") if ascendingSort => (a1: PreOrderEntity, a2: PreOrderEntity) => if (a1.status < a2.status) true else false
          case ("preStatusLnk") => (a1: PreOrderEntity, a2: PreOrderEntity) => if (a1.status > a2.status) true else false

          case _ => (a1: PreOrderEntity, a2: PreOrderEntity) => true
        } //end of match

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        masterList.appendAll(tempList.sortWith(sortingAlg))
        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

}