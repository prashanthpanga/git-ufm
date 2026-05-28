package net.metrosystems.ufm.preordering.comp

import java.util.Date
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.preordering.PreOrderingScreen
import net.metrosystems.ufm.preordering.entity.PreOrderPlatformFilterEntity
import net.metrosystems.ufm.preordering.entity.PreOrderStoreFilterEntity
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
import net.metrosystems.ufm.preordering.entity.PreOrderEntity
import util.control.Breaks._
import net.metrosystems.ufm.preordering.entity.PreOrderArticleEntity
import net.metrosystems.ufm.preordering.entity.PreOrderPublishEntity
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.util.MSCompSettings

class PreOrderStoreFilterPanel(id: String, modal: MSModalWindow, ms: PreOrderingScreen, salesValidFrom: Date, salesValidUntil: Date, preOrderingEntity: PreOrderEntity,disable:Boolean) extends MSFilterPanel(id, modal) {

  val dateFormat = RootApp.dateFormat
  lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()

 

  val lstStores = if (preOrderingEntity.fixedstoreDelDays != null && !preOrderingEntity.fixedstoreDelDays.isEmpty()) preOrderingEntity.fixedstoreDelDays.split(",").map(ele => transformer1(DateUtil.getDate(ele))).toList else List()
  val lstDcs = if (preOrderingEntity.fixedPlatformDeldays != null && !preOrderingEntity.fixedPlatformDeldays.isEmpty()) preOrderingEntity.fixedPlatformDeldays.split(",").map(ele => transformer(DateUtil.getDate(ele))).toList else List()
  var enable=false
  
  def transformer(date: Date) = {
    val enty = PreOrderPlatformFilterEntity(date, false)
    enty
  }
  def transformer1(date: Date) = {
    val enty = PreOrderStoreFilterEntity(false, date)
    enty
  }

  val date = if (salesValidFrom != null) salesValidFrom else new Date()
  var storeDeliverfromyDay = DateUtil.getPriviousDayDate(salesValidFrom)
  if(storeDeliverfromyDay.before(DateUtil.getCurrentDate())){
    storeDeliverfromyDay = DateUtil.getCurrentDate()
  }
  val storeDeliveryTO = DateUtil.getPriviousDayDate(salesValidUntil)
  
  var salesFromPreviousDate = DateUtil.getShiftedDay(storeDeliverfromyDay, actualParamConfig.corrLeadtimeBBXD)
  if(salesFromPreviousDate.before(DateUtil.getCurrentDate())){
    salesFromPreviousDate = DateUtil.getCurrentDate()
  }
  val salesToPreviousDate = DateUtil.getShiftedDay(storeDeliveryTO, actualParamConfig.corrLeadtimeBBXD)
 
var platformListView = ListBuffer[PreOrderPlatformFilterEntity]()
  if (lstDcs.isEmpty || lstDcs == null) {
    if(salesFromPreviousDate.after(DateUtil.getCurrentDate())){
    platformListView += (PreOrderPlatformFilterEntity(salesFromPreviousDate, false))
    }else{
      platformListView += (PreOrderPlatformFilterEntity(DateUtil.getCurrentDate(), false))
    }
  } else {
    platformListView ++= lstDcs
  }





  val form = new Form("filterform")
  this add (form)
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  mainwmc.setOutputMarkupPlaceholderTag(true)
  form.add(mainwmc)

  val dataView = new DataView[PreOrderPlatformFilterEntity]("body", new ListDataProvider(bufferAsJavaList(platformListView))) {
    def populateItem(item: Item[PreOrderPlatformFilterEntity]) = {
      val test = item.getModelObject.asInstanceOf[PreOrderPlatformFilterEntity]
      val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => {
        if (platformListView.size == 1) {
          platformListView.map(_.setSel_=(false))
          target.add(mainwmc)
        }
      }
      val isSelected = MSAjaxCheckBox("isSelect", VarModel(test.getSel, test.setSel_=), ajaxCheckBoxFunct)((MSCompSettings(() => true, () => disable)))
      item.add(isSelected)
      if (test.getOrderDayFrom == null) test.setOrderDayFrom_=(salesFromPreviousDate)
      var platformDay = MSRichDateTextField("platformDay", VarModel(test.getOrderDayFrom, test.setOrderDayFrom_=))(MSCompSettings(() => true, () => disable))
      platformDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          if (test.getOrderDayFrom != null) {
            var ref: PreOrderStoreFilterEntity = null
            if (StoreListView.map(_.orderDayFrom).filter(_ != null).isEmpty) {
              ref = PreOrderStoreFilterEntity(false, storeDeliverfromyDay)
              StoreListView.+=(ref)
            }
            
            if(test.getOrderDayFrom.after(StoreListView.map(_.orderDayFrom).max)){
              val prevDate = DateUtil.getPriviousDayDate(StoreListView.map(_.orderDayFrom).min)
              test.setOrderDayFrom_=(prevDate) 
            }

            if (test.getOrderDayFrom.before(salesFromPreviousDate)) {
              test.setOrderDayFrom_=(salesFromPreviousDate)
            }
            if (test.getOrderDayFrom.after(salesToPreviousDate)) {
              val prevDate = DateUtil.getPriviousDayDate(StoreListView.map(_.orderDayFrom).min)
              test.setOrderDayFrom_=(prevDate) 
             // test.setOrderDayFrom_=(salesToPreviousDate)
            }
                        
            
            if (ref != null)
              StoreListView.-=(ref)

            /* if (test.getOrderDayFrom.before(new java.util.Date)) {
              test.setOrderDayFrom_=(new java.util.Date)
            }*/
          }
          target.add(platformDay)
        }
      })
      item.add(platformDay)
    }
  }
  dataView.setOutputMarkupId(true)
  mainwmc.add(dataView)

   /* To select all the Platform Delivery... HeadCheck  */
  var isAlSelected = false
  var platformCheck = MSAjaxCheckBox("platformheadcheck", VarModel(isAlSelected, (bool: Boolean) =>
    {
      if (platformListView.size != 1) {
        isAlSelected_=(bool); platformListView.foreach(_.setSel_=(isAlSelected))
      }
    }), (target: AjaxRequestTarget) => { log.debug("check" + isAlSelected); target add mainwmc }, mainwmc)((MSCompSettings(() => true, () => disable)))

  mainwmc add platformCheck

 val platformAddRowButton = (target: AjaxRequestTarget) => {
      addRowPlatform()
     /* ms.buttonPanel.isRefreshEnable = true
      ms.buttonPanel.enableEditProjStatus = true
      target.add(ms.buttonPanel)*/
      enable = true
      target add mainwmc
    }
  
   /* Platform Delivery Add functions starts here */
  val platformAddRow = MSAjaxLink("platformAddRow", platformAddRowButton)((MSCompSettings(() => true, () => disable)))
   /* new AjaxLink("platformAddRow") {
    def onClick(target: AjaxRequestTarget) {
      addRowPlatform()
      target add mainwmc
    }
  }*/
  mainwmc add platformAddRow
  

    /* Platform Delivery Delete functions starts here */
  val platformDeleteRow = new AjaxLink("platformDeleteRow") {
    def onClick(target: AjaxRequestTarget) {
      deleteRowsPlatform()
     /* ms.buttonPanel.isRefreshEnable = true
      ms.buttonPanel.enableEditProjStatus = true
      target.add(ms.buttonPanel)*/
      target add mainwmc
      enable = true
    }
  }
  mainwmc add platformDeleteRow
  

  def addRowPlatform() = {
    log.debug("Add of DC delivery day triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} add of Platform delivery day process started")
    val max = platformListView.map(_.getOrderDayFrom)
    val maxDel = (max.max)
    if (maxDel.before(salesToPreviousDate)) {
      platformListView += (PreOrderPlatformFilterEntity(DateUtil.getNextDayDate(maxDel), false))
    } else {

    }
    log.info(s"${RootAppConstants.TRANS_END} add of Platform delivery day process ended")
  }
  

  def deleteRowsPlatform() = {
    log.debug("Delete of DC delivery day triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Delete of Platform delivery day process started")
    var checked = platformListView.filter(_.getSel)
    val unchecked = platformListView.filterNot(_.getSel)
    var headCheck = platformListView.head
    if (unchecked.isEmpty) {
      platformListView.clear()
      headCheck.setSel_=(false)
      platformListView.+=(headCheck)
      isAlSelected = false
    } else {
      val unchecked = platformListView.filter(!_.getSel)
      platformListView.clear()
      platformListView.++=(unchecked)
      isAlSelected = false

    }
  log.info(s"${RootAppConstants.TRANS_END} Delete of Platform delivery day process ended")
  }
  
  
  
  
  

  /* ------     Store Delivery Date --------*/


var StoreListView = ListBuffer[PreOrderStoreFilterEntity]() //++ storeList
  if (lstStores.isEmpty || lstStores == null) {
    if(storeDeliverfromyDay.after(DateUtil.getCurrentDate())){
      StoreListView.+=(PreOrderStoreFilterEntity(false, storeDeliverfromyDay))
    }else{
      StoreListView.+=(PreOrderStoreFilterEntity(false,DateUtil.getCurrentDate()))
    }
  } else {
    StoreListView ++= lstStores
  }


  val storeWmc = new WebMarkupContainer("wmc")
  storeWmc.setOutputMarkupId(true)
  storeWmc.setOutputMarkupPlaceholderTag(true)
  form.add(storeWmc)

  val storeDataView = new DataView[PreOrderStoreFilterEntity]("storeBody", new ListDataProvider(bufferAsJavaList(StoreListView))) {
    def populateItem(item: Item[PreOrderStoreFilterEntity]) = {
      val test = item.getModelObject.asInstanceOf[PreOrderStoreFilterEntity]
      val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => {
        if (StoreListView.size == 1) {
          StoreListView.map(_.isSelected = (false))
          target.add(storeWmc)
        }
      }
      item.add(MSAjaxCheckBox("isStoreSelect", VarModel(test.isSelected, test.isSelected_=), ajaxCheckBoxFunct)((MSCompSettings(() => true, () => disable))))
      if (test.orderDayFrom == null) test.orderDayFrom_=(storeDeliverfromyDay)
      val storeDay = MSRichDateTextField("storeDay", VarModel(test.orderDayFrom, test.orderDayFrom_=))((MSCompSettings(() => true, () => disable)))
      storeDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          if (test.orderDayFrom != null) {
            
             if(test.orderDayFrom.before(platformListView.map(_.getOrderDayFrom).min)){
              val nextDay = DateUtil.getNextDayDate(platformListView.map(_.getOrderDayFrom).min)
              test.orderDayFrom = nextDay
            }
            
           if (test.orderDayFrom.before(storeDeliverfromyDay)) {
              //test.orderDayFrom = storeDeliverfromyDay
             val nextDay = DateUtil.getNextDayDate(platformListView.map(_.getOrderDayFrom).min)
              test.orderDayFrom = nextDay
            }
            if (test.orderDayFrom.after(storeDeliveryTO)) {
              test.orderDayFrom = storeDeliveryTO
            }
           
          }
          target.add(storeDay)
        }
      })
      item.add(storeDay)
    }
  }
  storeDataView.setOutputMarkupId(true)
  storeWmc.add(storeDataView)
  

  /* To select all the store Delivery... HeadCheck  */
  var isAllSelected = false
  val storeCheck = MSAjaxCheckBox("storeheadcheck", VarModel(isAllSelected, (bool: Boolean) =>
    {
      if (StoreListView.size != 1) {
        isAllSelected_=(bool); StoreListView.foreach(_.isSelected = (isAllSelected))
      }
    }), (target: AjaxRequestTarget) => { log.debug("check" + isAllSelected); target add storeWmc }, storeWmc)((MSCompSettings(() => true, () => disable)))
  storeWmc add storeCheck

  //addRowStore()
   val storeAddRowButton = (target: AjaxRequestTarget) => {
     
     
    log.debug("Add of Store delivery day triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} add of Store delivery day process started")
    val max = StoreListView.map(_.orderDayFrom)
    val maxDel = (max.max)
    if (maxDel.before(storeDeliveryTO)) {
      StoreListView += PreOrderStoreFilterEntity(false, DateUtil.getNextDayDate(maxDel))
    }
     log.info(s"${RootAppConstants.TRANS_END} Add of Store delivery day process ended")
      /*ms.buttonPanel.isRefreshEnable = true
      ms.buttonPanel.enableEditProjStatus = true
      target.add(ms.buttonPanel)*/
      target add storeWmc
      enable = true
   }
  /* Store Delivery Add functions starts here */
   val storeAddRow =MSAjaxLink("storeAddRow", storeAddRowButton)((MSCompSettings(() => true, () => disable)))
  /*val storeAddRow =  MSAjaxLink("storeAddRow")((MSCompSettings(() => true, () => disable))) {
    def onClick(target: AjaxRequestTarget) {
      addRowStore()
      target add storeWmc
    }
  }*/
  
  storeWmc add storeAddRow
  
  

   /* Platform Delivery Delete functions starts here */
  val storeDeleteRow = new AjaxLink("storeDeleteRow") {
    def onClick(target: AjaxRequestTarget) {
      deleteRowsStore()
     /* ms.buttonPanel.isRefreshEnable = true
      ms.buttonPanel.enableEditProjStatus = true
      target.add(ms.buttonPanel)*/
      target add storeWmc
      enable = true
    }
  }
  storeWmc add storeDeleteRow
  

/*  def addRowStore() = {
    log.debug("Add of Store delivery day triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} add of Store delivery day process started")
    val max = StoreListView.map(_.orderDayFrom)
    val maxDel = (max.max)
    if (maxDel.before(storeDeliveryTO)) {
      StoreListView += PreOrderStoreFilterEntity(false, DateUtil.getNextDayDate(maxDel))
    }
     log.info(s"${RootAppConstants.TRANS_END} Add of Store delivery day process ended")
  }*/
  

  def deleteRowsStore() = {
   log.debug("Delete of Store delivery day triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Delete of Store delivery day process started")
    var checked = StoreListView.filter(_.isSelected)
    val unchecked = StoreListView.filterNot(_.isSelected)
    var headCheck = StoreListView.head
    //val res = testList(StoreListView.map(_.orderDayFrom),platformListView.map(_.getOrderDayFrom))
    if (unchecked.isEmpty) {
      StoreListView.clear()
      headCheck.isSelected = (false)
      StoreListView.+=(headCheck)
      isAllSelected = false
    } else {
      val unchecked = StoreListView.filter(!_.isSelected)
      StoreListView.clear()
      StoreListView.++=(unchecked)
      isAllSelected = false
    }
    log.info(s"${RootAppConstants.TRANS_END} Delete of Platform delivery day process ended")
  }

  
  /** OK button of a dialog */
  val okSubmitLink = MSAjaxLink("ok",
    (target: AjaxRequestTarget) => {
      if(enable == true){
       ms.buttonPanel.isRefreshEnable = true
      ms.buttonPanel.enableEditProjStatus = true
      target.add(ms.buttonPanel)
      }
      val stLst = StoreListView.map(_.orderDayFrom)
      preOrderingEntity.fixedstoreDelDays = stLst.map(ele => DateUtil.getDisplayDate(ele)).mkString(",")
      val dcLst = platformListView.map(_.getOrderDayFrom)
      preOrderingEntity.fixedPlatformDeldays = dcLst.map(ele => DateUtil.getDisplayDate(ele)).mkString(",")
      modal.close(target)

    },
    (target: AjaxRequestTarget) => {})
  form.add(okSubmitLink)

  /** Cancel button of a dialog */
  /*val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
      val t= ""
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })

  form.add(lnk)*/

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    
    val t= ""
    log.trace("...called onAbort")
    modal.close(target)

  } //end of onAbort

  def onExecute = (target: AjaxRequestTarget) => Unit

}