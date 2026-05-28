package net.metrosystems.ufm.orderimport.comp

import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.orderimport.OIScreen
import org.apache.wicket.request.resource.ContextRelativeResource
import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap }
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
import net.metrosystems.ufm.orderimport.entity.OIInfoEntity
import net.metrosystems.ufm.orderimport.entity.OIInfoEntity
import net.metrosystems.ufm.orderimport.entity.OIEntity
import net.metrosystems.ufm.orderimport.entity.OIInfoEntity
import net.metrosystems.ufm.stockorder.comp
import java.util.Date
import org.apache.wicket.markup.html.link.PopupSettings
import org.apache.wicket.markup.html.link.Link
import org.apache.wicket.markup.head.OnLoadHeaderItem
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.orderimport.entity.OIFileUploadExportHandler
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox

/**
 * A panel component whcih holds all the components and operations related to order import yellow panel.
 */
class OIPanel(id: String, ms: OIScreen) extends Panel(id) {

  /**To capture the page number of Article list data view pager*/
  var currArtListPage = 0
  /** Size of the page in page navigator for article list data view*/
  var pageSize = 20

  var newProId = 1L

  var oiFileUploadExportHandler: OIFileUploadExportHandler = null
  def getOIFileUploadExportHandler(): OIFileUploadExportHandler = {
    if (oiFileUploadExportHandler == null) oiFileUploadExportHandler = new OIFileUploadExportHandler(ms)
    oiFileUploadExportHandler
  }
  var currArtIndex = -1
  /**main list*/
  var masterList = ListBuffer[OIInfoEntity]()
  masterList.appendAll(getEntityData.sortWith(_.execId > _.execId))
  
  if (masterList.size > 0) {
    ms.setVisibilityStatus(false)
  } else { ms.setVisibilityStatus(true) }

  /**report list*/
  var reportList = ListBuffer[OIEntity]()

  /** Temp list will be used for sorting */
  var tempOILiBuf = ListBuffer[OIInfoEntity]()

  var selectedRow: OIInfoEntity = null
  var enableSendOrdStatus: Boolean = false

  doInitialize

  val proListForm = new Form("proListForm")
  add(proListForm)
  proListForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  proListForm.add(mainwmc)

  /**
   * Create Header List
   * The Header is created by adding AJAX Links to a WebMarkupContainer
   * Additionally we add the IDs of the Links to a ListMap
   * This ListMap is later used during the population of the data to decide if the column shall be visible or not
   * If the Header column is visible then the data column shall also be visible
   * and the other way round.
   */

  var linkMap = ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();
  val activeSl = "SL" + RootApp.vl

  mainwmc add createIndicatingAjaxLink("execLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("fileNameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("startDateLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("endDateLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("staLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("userLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("errorLnk", linkMap)
 
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    /**
     * The ascending variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true

    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /** Clear and append the existing mainPage list to temp list*/
        tempOILiBuf.clear(); tempOILiBuf.appendAll(masterList); masterList.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/

        var sortingAlg = this.getId() match {

          case ("execLnk") if ascendingSort => (a1: OIInfoEntity, a2: OIInfoEntity) => if (a1.execId < a2.execId) true else false
          case ("execLnk") => (a1: OIInfoEntity, a2: OIInfoEntity) => if (a1.execId > a2.execId) true else false

          case ("fileNameLnk") if ascendingSort => (a1: OIInfoEntity, a2: OIInfoEntity) => if (a1.fileName < a2.fileName) true else false
          case ("fileNameLnk") => (a1: OIInfoEntity, a2: OIInfoEntity) => if (a1.fileName > a2.fileName) true else false

          case ("startDateLnk") if ascendingSort => (a1: OIInfoEntity, a2: OIInfoEntity) => RootApp.dateTimeFormat.parse((a1.startDate)).after(RootApp.dateTimeFormat.parse(a2.startDate))
          case ("startDateLnk") => (a1: OIInfoEntity, a2: OIInfoEntity) => RootApp.dateTimeFormat.parse((a2.startDate)).after(RootApp.dateTimeFormat.parse(a1.startDate))

          case ("endDateLnk") if ascendingSort => (a1: OIInfoEntity, a2: OIInfoEntity) => RootApp.dateTimeFormat.parse((a1.endDate)).after(RootApp.dateTimeFormat.parse(a2.endDate))
          case ("endDateLnk") => (a1: OIInfoEntity, a2: OIInfoEntity) => RootApp.dateTimeFormat.parse((a2.endDate)).after(RootApp.dateTimeFormat.parse(a1.endDate))

          case ("staLnk") if ascendingSort => (a1: OIInfoEntity, a2: OIInfoEntity) => if (a1.status < a2.status) true else false
          case ("staLnk") => (a1: OIInfoEntity, a2: OIInfoEntity) => if (a1.status > a2.status) true else false

          case ("userLnk") if ascendingSort => (a1: OIInfoEntity, a2: OIInfoEntity) => if (a1.createdBy < a2.createdBy) true else false
          case ("userLnk") => (a1: OIInfoEntity, a2: OIInfoEntity) => if (a1.createdBy > a2.createdBy) true else false

          case _ => (a1: OIInfoEntity, a2: OIInfoEntity) => true
        } //end of match

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        masterList.appendAll(tempOILiBuf.sortWith(sortingAlg))

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
        //target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    msiAjaxLink.setOutputMarkupId(true)
    if (id.equalsIgnoreCase("slLnk")) msiAjaxLink.add(new MSLabel("activeSl", VarModel(activeSl)))
    if (id.equalsIgnoreCase("expLnk")) msiAjaxLink.setVisible(RootApp.canHoldMDLSExp.equals("J"))
    if (!id.equalsIgnoreCase("expLnk") || id.equalsIgnoreCase("expLnk") && RootApp.canHoldMDLSExp.equals("J")) linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /** To create the article list data view*/
  var ldv = new ListDataProvider[OIInfoEntity](masterList)
  var result = 0
  var result1=0
  var result2=0
  var msg=new ListBuffer[String]()
  var messages = (result, ListBuffer[String]())
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  val doErrorFuncDisable = (target: AjaxRequestTarget) => {
    log.debug("This link is disabled")
  }

  var oiInfoDataView = new DataView[OIInfoEntity]("projectList", ldv) {
    val serialVersionUID = 1L

    @Override
    def populateItem(item: Item[OIInfoEntity]) {
      /**Reassign the page size, if user changes the page size*/
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      /** To capture the selected row/object in the data view */
      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          target.appendJavaScript("$('tr.selected').css('font-weight' , 'bold');")
          target.appendJavaScript("$('tr:not(.selected)').css('font-weight' , 'normal');")
          selectedRow = item.getModelObject()
          checkIsSelectedRow
          selectedRow.isSelectedRow_=(true)
          target.add(mainwmc)
        }
      })

      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */

      val wmc = new AssortWMC("wmc", item)

      wmc.setOutputMarkupId(true)
      item add wmc

      /**
       * Creating columns for the master record in the article table.
       * dummy columns are necessary, as some columns will have no values in the master record,
       * but it is needed to be able to hide and show the columns.
       */

      val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
      val doDisableModalFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
      val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

      val projectEntity = item.getModelObject()

      projectEntity.isSelectedRow match {
        case true => wmc.add(new AttributeModifier("class", "selected"))
        case _    => {}
      }

      wmc.add(new MSLabel("execId", VarModel(projectEntity.execId)).setVisible(linkMap.get("execLnk").get.isVisible))
      wmc.add(new MSLabel("fileName", VarModel(projectEntity.fileName)).setVisible(linkMap.get("fileNameLnk").get.isVisible))
      wmc.add(new MSLabel("startDate", VarModel(projectEntity.startDate)).setVisible(linkMap.get("startDateLnk").get.isVisible))
      wmc.add(new MSLabel("endDate", VarModel(projectEntity.endDate)).setVisible(linkMap.get("endDateLnk").get.isVisible))
      wmc.add(new MSLabel("status", VarModel(projectEntity.status)).setVisible(linkMap.get("staLnk").get.isVisible))
      wmc.add(new MSLabel("createdBy", VarModel(projectEntity.createdBy)).setVisible(linkMap.get("userLnk").get.isVisible))

      val doSendOrderFunc = (target: AjaxRequestTarget) => {
        log.debug("DSD Ord send update triggered")
        try {
          var generEntities = ms.getOIReadGlue.getEntities(projectEntity.execId, ms.yellowPanel.vPuar.toInt)
          val DSDOrders = generEntities.filter(_.ordTyp == RootAppConstants.DSD_TYP)
          val RUSHOrders = generEntities.filter(_.ordTyp == RootAppConstants.RUSU_TYP)
          val StockOrders = generEntities.filter(_.ordTyp == RootAppConstants.STOC_TYP)
          val StockDisOrders = ms.getOIReadGlue.getStockDistEntities(projectEntity.execId, ms.yellowPanel.vPuar.toInt)

          if (StockDisOrders.size > 0) {
            try {
              StockDisOrders.groupBy(mele => (mele._4, mele._6)).foreach {
                ele =>
                  {
                    val orders = ele._2.filter(_._1 > 0).map(ele => (ele._1, ele._2, ele._10))
                    result1 = getOIFileUploadExportHandler().doSetEPR4Export(orders)
                    result2 = getOIFileUploadExportHandler().doIns2Steuerung(ele._1._2, ele._1._1)
                    if (result1 != 0 || result2 != 0)
                      result = 1
                  }
              }
              if (result != 0) {
                msg.+=(ms.getKeyVal("omsdArtExportFailed"))
                messages._2.++=(msg)
              } else {
                msg.+=(ms.getKeyVal("omsdArtExportSuccess"))
                messages._2.++=(msg)
              }
            } catch {
              case e: Exception => log.error("Error occured in  exporting StockDistribution Orders  in FileUpload ", e)
            }
          }
          if (RUSHOrders.size > 0) {
            try {
              RUSHOrders.toList.groupBy(ele => (ele.delDay, ele.suppNo, ele.projId)).foreach {
                ele =>
                  {
                    var ordList = ele._2.map(_.ordNo)
                    log.debug("File Upload export for Rush order  triggered")
                    val res = getOIFileUploadExportHandler().doExportOrders(RootAppConstants.RUSH_TYP, ele._2.head.ordDay, ele._2.head.delDay, ele._2.head.suppNo, ele._2.head.sid, ordList, ele._2.head.puar, ele._2.head.projId, ele._2.head.dcDeldate)
                    if (res._1 != 0) result = res._1
                    messages._2.++=(res._2)
                  }
              }
            } // end of try
            catch {
              case e: Exception => log.error("Error occured in  exporting RushOrders in FileUpload ", e)
            }
          }
          if (StockOrders.size > 0) {
            try {
              StockOrders.toList.groupBy(_.delDay).foreach {
                ele =>
                  {
                    var ordList = ele._2.map(_.ordNo)
                    log.debug("File Upload export for stoc order  triggered")
                    val res = getOIFileUploadExportHandler().doExportOrders(RootAppConstants.STOC_TYP, ele._2.head.ordDay, ele._2.head.delDay, ele._2.head.suppNo, ele._2.head.sid, ordList, ele._2.head.puar)
                    if (res._1 != 0) result = res._1
                    messages._2.++=(res._2)
                  }
              }
            } //end of try
            catch {
              case e: Exception => log.error("Error occured in  exporting StockOrders   in FileUpload", e)
            }
          }
          if (DSDOrders.size > 0) {
            try {
              DSDOrders.toList.groupBy(ele => (ele.delDay, ele.sid, ele.suppNo)).foreach {
                ele =>
                  {
                    log.debug("File Upload export for DSD order  triggered")
                    val res = getOIFileUploadExportHandler().doExportOrders(RootAppConstants.DSD_TYP, ele._2.head.ordDay, ele._1._1, ele._1._3, ele._1._2, List(ele._2.head.ordNo), ele._2.head.puar)
                    if (res._1 != 0) result = res._1
                    messages._2.++=(res._2)
                  }
              }
            } // end of try
            catch {
              case e: Exception => log.error("Error occured in  exporting DSDOrders in FileUpload  ", e)
            }

          }
          try {
            messages._1 match {
              case 0 => {
                /**Handling EdI messages */
                messages._2.filter(ele => (ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach(ms.showInfo(_, target))
                messages._2.filterNot(ele => (ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach(ms.showInfoMsg(_, target))
                if (!((messages._2.contains("Export to MDLS failed! Technical message: ") || messages._2.contains("Export to store failed! Technical message:")) || messages._2.contains("Export to MMS CB failed! Technical message:") || messages._2.contains("Export error file transfer for EDI") || messages._2.contains("Export error file transfer for VTO") || (messages._2.contains("Export error file transfer for EDI") || messages._2.contains("Export error file transfer for VTO") || messages._2.contains("Export to Store not successfully processed") || (messages._2.contains("The DSD export was not successful")) || (messages._2.contains("Export to Store not successfully processed")) || messages._2.contains("Email sending is faild for the supplier because Email address is not found!") || messages._2.contains("FAX sending is faild for the supplier") || (messages._2.contains("The DSD export was not successful")))))
                  projectEntity.isSendBtnEnable = (false)
              }
              case -1 => { ms.showInfoMsg("Send Order processes Aborted ", target); messages._2.foreach(ms.showInfoMsg(_, target)) }
              case _  => log.info("No matching condition :" + messages)
            }
          } //end of try
          catch {
            case e: Exception => log.error("Error occured while attaching messages in FileUpload  ", e)
          }
          target.add(wmc)
        } catch {
          case e: Exception => log.error("error occured while processing doSenderFun in FileUpload", e)
        }
      } //end of Dosend Func

      /* Using the Link component, as AjaxLink does not opens a new window*/
      val fileUploadReport = new Link("exp") {
        def onClick() {
          log.debug("Report button Clicked........")
          selectedRow = item.getModelObject()
          launchErrorReport()
        }
        override def onConfigure() = {
          setVisible(projectEntity.isErrExists)
          setEnabled(true)
        }
      }

      val doModalFunc = (target: AjaxRequestTarget) => {
        ms.openFileUploadModelDateChange(target, projectEntity)
      }

      /* Sets the pop up settings*/
      var popupSett = new PopupSettings("_oireport", PopupSettings.RESIZABLE | PopupSettings.SCROLLBARS)
      popupSett.setHeight(1200)
      popupSett.setWidth(1000)
      fileUploadReport.setPopupSettings(popupSett)

      /* Sets the target as blank, so that it opens in a new window*/
      fileUploadReport.add(new AttributeModifier("target", "_blank"));
      fileUploadReport.setOutputMarkupId(true)
      wmc.add(fileUploadReport)
      val expDisable = MSAjaxLink("expDisable", doErrorFuncDisable, doErrorFunc, wmc)(MSCompSettings(() => !projectEntity.isErrExists, () => true))
      val dateChange = MSAjaxLink("chdelday", doModalFunc, doModalFunc, wmc)(MSCompSettings(() => (projectEntity.status == RootAppConstants.STATUS_WAIT && !projectEntity.isErrExists), () => true))
      val dateChangeDisable = MSAjaxLink("chdeldayDisable", doDisableModalFunc, doModalFunc, wmc)(MSCompSettings(() => !(projectEntity.status == RootAppConstants.STATUS_WAIT), () => true))
      var sendOrderDisable = MSAjaxLink("sendOrderDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Send order")(MSCompSettings(() => (!projectEntity.isSendBtnEnable) && !((projectEntity.status == RootAppConstants.STATUS_IWO) || (projectEntity.status == RootAppConstants.STATUS_ERR) || (projectEntity.status == RootAppConstants.STATUS_TERMINATE) || (projectEntity.status == RootAppConstants.STATUS_WAIT) || projectEntity.isErrExists), () => false))
      var sendOrderInWork = MSAjaxLink("sendOrderInWork", doDisableFunc, doErrorFunc, wmc, toolTip = "Send order")(MSCompSettings(() => (!projectEntity.isSendBtnEnable) && ((projectEntity.status == RootAppConstants.STATUS_IWO) || (projectEntity.status == RootAppConstants.STATUS_TERMINATE) || (projectEntity.status == RootAppConstants.STATUS_ERR) || (projectEntity.status == RootAppConstants.STATUS_WAIT) || projectEntity.isErrExists), () => false))
      var sendOrder = MSAjaxLink("sendOrder", doSendOrderFunc, doErrorFunc, wmc, toolTip = "Send order")(MSCompSettings(() => projectEntity.isSendBtnEnable && (projectEntity.status == RootAppConstants.STATUS_DONE) && (!projectEntity.isErrExists), () => projectEntity.isSendBtnEnable))
      val osDelCheck = MSCheckBox("osDeldayCheck", VarModel(projectEntity.isOSCheck,projectEntity.isOSCheck_=), wmc)(MSCompSettings(() => (true), () => false))
      osDelCheck.setOutputMarkupId(true)
      
      /*To enable save button*/
      sendOrder.setOutputMarkupId(true)
      sendOrderDisable.setOutputMarkupId(true)
      sendOrderInWork.setOutputMarkupId(true)

      wmc.add(sendOrder)
      wmc.add(sendOrderDisable)
      wmc.add(sendOrderInWork)
      item add wmc
    } //end of populateItem
  } //end of art list DataView object

  oiInfoDataView.setOutputMarkupId(true)
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  oiInfoDataView.setItemsPerPage(pageSize) 
  oiInfoDataView 
 //end of createDataView  
  mainwmc.add(oiInfoDataView)

  var oiReport = new ListBuffer[OIEntity]

  def launchErrorReport() {
    log.debug("calling report query")

    /*Fetches the Store Order history for the past 14 days for the selected articles in the filter panel */

    reportList = if (selectedRow != null) ms.getOIReadGlue.getErrInfo(selectedRow, ms.yellowPanel.vPuar.toInt, DateUtil.toSqlDate(ms.yellowPanel.vOrderDay)) else reportList

    setArticleInfo(reportList)
    storeReportResult(reportList)

    /* Sets the List of Report Data to be displayed in the Store Report*/
    this.getSession().setAttribute("oiReport", oiReport)

    /* Invokes the Store Report */
    setResponsePage(classOf[OIReportPanel])
  } //end of launchErrorReport

  /** set the article information like article desc from "In Memory Data" */
  def setArticleInfo(reportList: ListBuffer[OIEntity]) = {
    val artMD = RootApp.proxyMD.getArticleInfoMap().filter(ele => (DateUtil.toSqlDate(ms.yellowPanel.vOrderDay).compareTo(ele._2.fromDate) >= 0 && DateUtil.toSqlDate(ms.yellowPanel.vOrderDay).compareTo(ele._2.toDate) <= 0))
    reportList.foreach(OIEle => {
      val ele = artMD.get(OIEle.avg)
      (ele != None) match {
        case true =>
          OIEle.artDesc_=(ele.get.articleDescription)
        case false => "" /* do nothing*/
      }
    }) // end of dsd order list loop
    reportList
  } // end  setArticleInfo

  /**
   * Prepares the list for display in the store report for the past 14 days
   */
  def storeReportResult(hmReport: ListBuffer[OIEntity]) = {

    oiReport.clear

    hmReport.foreach(ele => {
      /* Create a new entity for each DC */
      //val rep= new OIEntity(ele.puar,ele.assortment,ele.projID,new Date(),"fileName",new Date(),100,10,1,50,5,25,10,"status",1l,100,"error")
      oiReport.append(ele)

    })
  } //end of  storeReportResult
  
  def setBtnEnabled(isEnabled: Boolean, target: AjaxRequestTarget) = {
    this.enableSendOrdStatus = isEnabled
    target.add(mainwmc)
  } //end of setSaveEnabled

  mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  mainwmc.add(new TableHighlightBehavior("#pageList"))

  /** Script to make selected row's font bold*/
  val jqBold = new AbstractDefaultAjaxBehavior {
    def respond(target: AjaxRequestTarget) {}
    override def renderHead(comp: Component, response: IHeaderResponse) {
      val str = """
			  	$('tr.selected').css('font-weight' , 'bold');	  	
			  	
			  	"""
      //      response.renderOnLoadJavaScript(str)
      response.render(OnLoadHeaderItem.forScript(str))
    }
  }
  mainwmc.add(jqBold)

  /** Adding the article list pager */
  var importListPager = new MSPagingNavigatorWithSizeControl("pager", oiInfoDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      mainwmc.add(oiInfoDataView)
      target add mainwmc
    } //end of onAjaxEvent 
  } //end of artListPager
  mainwmc.add(importListPager)
  importListPager.getPageable().setCurrentPage(setProjectPage)

  def getMainpage = ms

  def doInitialize = {
    (masterList.size > 0) match {
      case true => {
        val optSelRow = masterList.filter(_.isSelectedRow).headOption
      }
      case _ => /* Nothing to do */
    }
  } //end of doInitialize

  def checkIsSelectedRow = masterList.filter(_.isSelectedRow).foreach(_.isSelectedRow_=(false))

  def callAfterRefresh = {
    checkIsSelectedRow
    selectedRow = masterList.head
    selectedRow.isSelectedRow_=(true)
  }

  /** To set page number based on selected project */
  def setProjectPage(): Int = {
    val index = masterList.indexOf(selectedRow) + 1
    currArtListPage = index > pageSize match {
      case true  => if (index % pageSize == 0) (index / pageSize) - 1 else (index / pageSize)
      case false => 0
    }
    currArtListPage
  }

  /**
   * To get the test data, list of OSGroupEntity
   */
  def getEntityData: ListBuffer[OIInfoEntity] = {
    val liResult: ListBuffer[OIInfoEntity] = ListBuffer()
    try {
      log.debug(" Filter params:" + ms.yellowPanel.vPuar + " " + ms.yellowPanel.vOrderDay)
      liResult.appendAll(ms.getOIReadGlue.getFileLoadInfo(ms.yellowPanel.vPuar.toInt, DateUtil.toSqlDate(ms.yellowPanel.vOrderDay)))
      log.debug("No of fetched items:" + liResult.size)
    } catch {
      case e: Exception => log.error("getEntity data for OrderImport is faild:", e)
    }

    liResult
  } //end of getEntityData

} //end of OIPanel