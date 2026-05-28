package net.metrosystems.ufm.order.selfservicestock.comp

import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.joda.time.DateTime
import org.joda.time.MutableDateTime
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.generalparameter.entity.PuarCutOffTimeEntity
import net.metrosystems.ufm.generalparameter.entity.PurchaseAreaTabGlue
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import scala.collection.mutable.HashMap
import java.sql.SQLException
import java.text.SimpleDateFormat
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.RootAppConstants
import scala.collection.immutable.ListMap

class SelfServiceStockOrderFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, mainPage: SelfServiceStockOrderScreen) extends MSFilterPanel(id, modal) {

  val rootSession = getSession().asInstanceOf[RootSession]

  val dateFormat = RootApp.dateFormat
  /**
   * Create Form component and all other components
   * to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  /** PUAR List preparation with respect to user role access */
  
  val puarList: ListBuffer[String] = ListBuffer()
  setPuarList()
  def setPuarList() = {
    val z = mainPage.screenPuarList.get("masterData.ordering.selfservicestockorders.main_menu").get.map(_.toInt)
    val puars = mainPage.screenPuarList.get("masterData.ordering.selfservicestockorders.main_menu") match {
      case Some(x) => rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct.intersect(mainPage.screenPuarList.get("masterData.ordering.selfservicestockorders.main_menu").get)
      case None    => rootSession.userAssortments.map(assortment => assortment.puar.toString)
    }
    puarList.appendAll(puars.distinct)
  }

  val salesLineList = new ListBuffer[String]
  salesLineList.append(RootApp.vl.toString)
  
  val storeIdList = new ListBuffer[String]
  var storeInfo = ListMap(rootSession.userStoresInfo.toSeq.sortBy(_._1).reverse: _*)
  storeInfo.toList.sortWith((a, b) => a._1 < b._1).map(a => storeIdList.+=((a._1.toString) + " - " + (a._2)).toString)

  def intConverter(s: String) = {

    if (Option(s) != None) Option(s.toInt) else None
  }
  def longConverter(s: String) = {

    if (Option(s) != None) Option(s.toLong) else None
  }
  def stringConverter(s: String) = {
    if (Option(s) != None) Option(s) else None
  }

  def dateConverter(s: String) = {
    if (Option(s) != None) Option(DateUtil.getDate(s)) else None
  }

  def dateFormatter(d: Date): String = {
    DateUtil.formatDate(d)
  }

  var selfServiceStockOrderCriteria = mainPage.selfServiceStockOrderCriteria

  var salesLineField = new DropDownChoice("salesLine", VarModel(selfServiceStockOrderCriteria.salesLine, selfServiceStockOrderCriteria.salesLine_=, intConverter), salesLineList)
  salesLineField.setOutputMarkupId(true)
  salesLineField.setNullValid(false)
  f7FocusComp = salesLineField
  form.add(salesLineField)
  var varModelPurchaseAreaField = VarModel(selfServiceStockOrderCriteria.getPurchaseArea, selfServiceStockOrderCriteria.setPurchaseArea)
  var purchaseAreaField = new DropDownChoice("purchaseArea", varModelPurchaseAreaField, puarList.distinct)
  purchaseAreaField.setOutputMarkupId(true)
  purchaseAreaField.setNullValid(false)
  f7FocusComp = purchaseAreaField
  form.add(purchaseAreaField)

  var varModelStore = VarModel(selfServiceStockOrderCriteria.getStoreId, selfServiceStockOrderCriteria.setStoreId)
  var storeIdField = new DropDownChoice("storeID", varModelStore, storeIdList)
  storeIdField.setOutputMarkupId(true)
  storeIdField.setNullValid(false)
  form.add(storeIdField)

  var orderDayVarModel = VarModel(selfServiceStockOrderCriteria.getOrderDay, selfServiceStockOrderCriteria.setOrderDay)
  var orderDayField = new MSRichDateTextField("orderDay", orderDayVarModel)
  orderDayField.setOutputMarkupId(true)
  f7FocusComp = orderDayField
  form.add(orderDayField)
  
   val merchGrp = new MSRichGenTextField("merchGrp", VarModel(selfServiceStockOrderCriteria.merchGrp, selfServiceStockOrderCriteria.merchGrp_=))
  merchGrp.setOutputMarkupId(true)
  form.add(merchGrp)
  
  def onAbort = (target: org.apache.wicket.ajax.AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  }

  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    // if F8 shall be limited to execute only when modal is shown ...    
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {

        if ( verifyTimeIntervalAndPermissionForSelfService()) {
        var submitParameters: PageParameters = new PageParameters
        submitParameters.set(SelfServiceStockOrderOperations.PARAMETER_PURCHASE_AREA, selfServiceStockOrderCriteria.getPurchaseArea())
        submitParameters.set(SelfServiceStockOrderOperations.PARAMETER_SALES_LINE, selfServiceStockOrderCriteria.salesLine.get)
        submitParameters.set(SelfServiceStockOrderOperations.PARAMETER_STORE_ID, selfServiceStockOrderCriteria.getStoreId)
        submitParameters.set("isFromfilter", "true")
        submitParameters.set(SelfServiceStockOrderOperations.PARAM_MERCH_GRP,selfServiceStockOrderCriteria.merchGrp)
        submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
        submitParameters.set("tranEnd", RootAppConstants.TRANS_END)

        if (orderDayField.getModelObject() == null) submitParameters.set(SelfServiceStockOrderOperations.PARAMETER_ORDER_DAY, "")
        else submitParameters.set(SelfServiceStockOrderOperations.PARAMETER_ORDER_DAY, dateFormat format (selfServiceStockOrderCriteria.getOrderDay()))

        target.add(mainPage.feedbackPanel)
          log.debug("Access Granted for self service stock order screen")
          setResponsePage(classOf[SelfServiceStockOrderScreen], submitParameters)

        } else {
          log.debug("Access denied for self service stock Order screen")
          var messageParameters = HashMap[String, String]()
          messageParameters += ("purchaseArea" -> selfServiceStockOrderCriteria.getPurchaseArea().toString())
          messageParameters += ("storeNumber" -> selfServiceStockOrderCriteria.storeId.get.toString())

            mainPage.showErrorMsg(mainPage.getKeyValue("masterData.ordering.selfservicestockorders.intervalNotValidOrStoreIsNotEnabled", messageParameters), target)
          }

      	} catch {
        case e: Throwable => log.error("Unable to set the selected values in filter:" ,e)
      }
    } else {
      log.debug("called F8, but no modal.shown ...")
    }

  }

  /**
   * Verify that during the current time the store is allowed (either by exception or normal rules) to access the
   * self service stock order screen.
   *
   */
  def verifyTimeIntervalAndPermissionForSelfService(): Boolean = {
    var allowAccess = false;
    var connection: java.sql.Connection = null
    try {
      connection = RootApp.datasource.getConnection
      val puarGlue = new PurchaseAreaTabGlue(rootSession.userId())

      if (selfServiceStockOrderCriteria.purchaseArea != None && selfServiceStockOrderCriteria.salesLine != None && selfServiceStockOrderCriteria.storeId != None) {
        //if access is allowed per PUAR
        var puarCutOffTimeEntities = puarGlue.loadCutOffTimes(selfServiceStockOrderCriteria.purchaseArea.get).filterNot(emptyPurchaseAreaCutOffEntities)
        //find general parent entity. 
         val mainPurchaseAreaCutOffTimeEntity = puarCutOffTimeEntities.find(entity => entity.store == None)
         
		val puarCondition = puarCutOffTimeEntities.filter(_.selfServiceEnabledStore).exists(isSelfServiceDuringTimeInterval)
          //get specific per store  exception

         val puarCutOffTimeEntitiesPerStore = puarGlue.getCutOffTime(selfServiceStockOrderCriteria.purchaseArea.get, selfServiceStockOrderCriteria.salesLine.get, selfServiceStockOrderCriteria.storeId.get.split("-").head.trim().toInt, connection)         
         val storeExceptionCondition = (!puarCutOffTimeEntitiesPerStore.isEmpty && puarCutOffTimeEntitiesPerStore.head.selfServiceEnabledStore) && (mainPurchaseAreaCutOffTimeEntity != None && isSelfServiceDuringTimeInterval(mainPurchaseAreaCutOffTimeEntity.get)) 
          //if access is allowed per PUAR or there is an exception allowing the access.
         allowAccess = (puarCutOffTimeEntitiesPerStore.isEmpty && puarCondition) || storeExceptionCondition
      }
    } catch {
      case sqlE: SQLException => {
        log.error("Getting purchase area  Cutofftime entities failed due to db exception:" ,sqlE)
        connection.rollback()
        throw sqlE
      }  
      case e: Throwable => {
        log.error("Getting purchase area  Cutofftime entities failed:" ,e)
        connection.rollback()
        throw e
      }
    } 
     
    finally {
      if (connection != null) {
        connection.close()
      }
    }
    def emptyPurchaseAreaCutOffEntities(puarCutOffTimeEntity: PuarCutOffTimeEntity): Boolean = {
      puarCutOffTimeEntity.selfServiceStartTime == None || puarCutOffTimeEntity.selfServiceEndTime == None
    }

    def isSelfServiceDuringTimeInterval(puarCutOffTimeEntity: PuarCutOffTimeEntity): Boolean = {

      val timeFormat = new SimpleDateFormat("HH:mm")
      val dateTimewithSesFormat = new SimpleDateFormat("dd.MM.yyyy HH:mm:ss")
      val currTime =  (DateUtil.getLocalDateTime(dateTimewithSesFormat.format(new Date()), timeFormat))
      val currentDate = getDateTimeForToday(currTime)

      val selfServiceStartTime = getDateTimeForToday(puarCutOffTimeEntity.selfServiceStartTime.get.toString)
      val selfServiceEndTime = getDateTimeForToday(puarCutOffTimeEntity.selfServiceEndTime.get.toString)
      (currentDate.isBefore(selfServiceEndTime) && currentDate.isAfter(selfServiceStartTime))
    }
    def getDateTimeForToday(hourAndMinute: String): DateTime = {
      val dateTime = new MutableDateTime()
      dateTime.setMinuteOfHour(hourAndMinute.split(":")(1).toInt)
      dateTime.setHourOfDay(hourAndMinute.split(":")(0).toInt)
      //dateTime.setZone(DateTimeZone.)
      dateTime.toDateTime()
    }
    allowAccess  
  }

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {

      onExecute(target)

    },
    (target: AjaxRequestTarget, form: Form[_]) => {})

  form.add(okSubmitLink)

  /** Cancel button of a dialog */
  val cancelLink = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  form.add(cancelLink)

}