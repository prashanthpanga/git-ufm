package net.metrosystems.ufm.ordermaintenance.stocord.comp

import java.util.Date
import scala.collection.JavaConversions._
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxSortLink
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.generalparameter.comp.CreateCutoffTimePanel
import net.metrosystems.ufm.generalparameter.comp.CreatePuarPanel
import net.metrosystems.ufm.generalparameter.comp.Validate
import net.metrosystems.ufm.generalparameter.entity.PurchaseAreaTabGlue
import net.metrosystems.ufm.generalparameter.entity.SalesLineTabGlue
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOReadGlue
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior }
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.ordermaintenance.stocord.OMSOValidation
import org.apache.wicket.model.IModel
import org.apache.wicket.AttributeModifier
import org.apache.wicket.model.Model
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.preordering.comp.PreOrdSuppSearchPanel
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOArticleEntity

/**
 * Order Maintenance base panel which holds the order information.
 */
class OMSOBasePanel(id: String, loggedInUserId: String, ms: OMScreen) extends Panel(id) {
  /* Model list of mainPage table (mainPage) */
  var ordList: ListBuffer[OMSOOrderEntity] = new ListBuffer()
  val validate = new OMSOValidation(ms)
  val STATUS_ORD_PRE_DEL = "ORD_PRE_DEL"
  val STATUS_ORD_DEL = "ORD_DEL"

  val qtyPriceStatusLi = List(RootAppConstants.STATUS_PR_UPD, RootAppConstants.STATUS_QU_UPD)
  val updSatausLi = List(RootAppConstants.STATUS_ADD, RootAppConstants.STATUS_CLO, RootAppConstants.STATUS_PRE_DEL)
  val suppCommStatusLi = List(RootAppConstants.STATUS_PR_UPD, RootAppConstants.STATUS_QU_UPD, RootAppConstants.STATUS_ADD, RootAppConstants.STATUS_PRE_DEL, RootAppConstants.STATUS_PR_QU_UPD)

  val selFLEnty = ms.getFilterEntity()
  if (selFLEnty == None) ms.loadPageParams;
  val readGlue = new OMSOReadGlue(selFLEnty)
  ordList.appendAll(getEntityData())
  doCheckEmptyStatus()

  var currPuarPage = 1
  var pageSize = 10
  
  val dcListSize = selFLEnty.map(_.dcNos.size).getOrElse(0)
  
  /* For feedback panel messages */
  var sortOrder = false

  val ordForm = new Form("ordForm")
  this add (ordForm)
  ordForm.setOutputMarkupId(true)

  val ordWmc = new WebMarkupContainer("ordWmc")
  ordWmc.setOutputMarkupId(true)
  ordWmc.setOutputMarkupPlaceholderTag(true)
  ordForm.add(ordWmc)

  var selectedOrd: OMSOOrderEntity = if (ordList.size > 0) ordList.head else null

  /* Temp list will be used for sorting */
  var tempOrdLiBuf = new ListBuffer[OMSOOrderEntity]

  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred in OM Screen***********") }
  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }

  /* Select all articles check box component and function */
  var isAllOrdsSelected = false
  MSAjaxCheckBox("selAllOrders", VarModel(isAllOrdsSelected,
    (bool: Boolean) => {
      isAllOrdsSelected_=(bool);
      ordList.foreach(ord => { if (ms.soBtnPnl.operation.filterSuppCommOrdsForResend(ord) || (ord.ordStatus == RootAppConstants.STATUS_NOTIFIED && ord.articles.exists { x => x.ordQty > 0})) ord.isSelected_=(isAllOrdsSelected) else ord.isSelected_=(false) })
    }),
    //UFM-578 enhancement of Web Service to TO for resend functionality
    (target: AjaxRequestTarget) => {
      ms.soBtnPnl.enableResendStatus = (ordList.size == ordList.filter(eleOrd => eleOrd.isSelected && eleOrd.ordStatus == RootAppConstants.STATUS_EXP && (eleOrd.articles.size == eleOrd.articles.filter(eleArt =>
        (eleArt.artStatus == RootAppConstants.STATUS_EXP)).size)).size)
      /* UFM-804 if we check Head check of orders , then all the orders selected except deleted order */
      if(ms.getFilterEntity().get.isNotifiedOrders)ms.soBtnPnl.enableExportStatus = (ordList.filter { x => x.articles.exists { x => x.ordQty > 0 }}.size == ordList.filter(eleOrd => eleOrd.isSelected && eleOrd.ordStatus == RootAppConstants.STATUS_NOTIFIED && (eleOrd.articles.size == eleOrd.articles.filter(eleArt =>
       (eleArt.artStatus == RootAppConstants.STATUS_NOTIFY || eleArt.artStatus.isEmpty())).size)).size)       
      target add ms.soBtnPnl.wmc;
      target add ordWmc
    }, ordWmc)(MSCompSettings(() => true, () => (ms.isFullAccess)))
  
  /* Create table header List */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  ordWmc add createIndicatingAjaxLink("ordNoLink", linkMap, classOf[Int])
  ordWmc add createIndicatingAjaxLink("ordDayLink", linkMap, classOf[Int])
  ordWmc add createIndicatingAjaxLink("delDayLink", linkMap, classOf[Int])
  ordWmc add createIndicatingAjaxLink("EditLink", linkMap, classOf[Int])
  ordWmc add createIndicatingAjaxLink("oldDelDayLink", linkMap, classOf[Int])
  ordWmc add createIndicatingAjaxLink("suppNoLink", linkMap, classOf[Int])
  ordWmc add createIndicatingAjaxLink("suppNameLink", linkMap, classOf[Int])
  ordWmc add createIndicatingAjaxLink("dcLink", linkMap, classOf[Int])
  ordWmc add createIndicatingAjaxLink("ordStatusLink", linkMap, classOf[Int])

  /* To handle ajax links click operation */
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        /* Clear and append the existing mainPage list to temp list*/
        tempOrdLiBuf.clear(); tempOrdLiBuf.appendAll(ordList)
        ordList.clear
        var sortingAlg = this.getId() match {
          case ("ordNoLink") if ascendingSort => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => if (a1.ordNo < a2.ordNo) true else false
          case ("ordNoLink") => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => if (a1.ordNo > a2.ordNo) true else false
          case ("ordDayLink") if ascendingSort => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => a1.ordDay.after(a2.ordDay)
          case ("ordDayLink") => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => a2.ordDay.after(a1.ordDay)
          case ("delDayLink") if ascendingSort => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => a1.delDay.after(a2.delDay)
          case ("delDayLink") => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => a2.delDay.after(a1.delDay)
          case ("oldDelDayLink") if ascendingSort => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => if (a1.oldDelDay == null) true else if (a2.oldDelDay== null) false else if (a1.oldDelDay.after(a2.oldDelDay)) true else false 
          case ("oldDelDayLink") => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) =>  if (a1.oldDelDay == null) false else if (a2.oldDelDay== null) true else if (a1.oldDelDay.after(a2.oldDelDay)) false else true 
          case ("suppNoLink") if ascendingSort => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => if (a1.suppNo < a2.suppNo) true else false
          case ("suppNoLink") => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => if (a1.suppNo > a2.suppNo) true else false
          case ("suppNameLink") if ascendingSort => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => if (a1.suppName < a2.suppName) true else false
          case ("suppNameLink") => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => if (a1.suppName > a2.suppName) true else false
          case ("dcLink") if ascendingSort => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => if (a1.dcNo < a2.dcNo) true else false
          case ("dcLink") => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => if (a1.dcNo > a2.dcNo) true else false
          case ("ordStatusLink") if ascendingSort => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => if (a1.ordStatus == null) true else if (a2.ordStatus == null) false else if (a1.ordStatus < a2.ordStatus) true else false
          case ("ordStatusLink") => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => if (a1.ordStatus == null) false else if (a2.ordStatus == null) true else if (a1.ordStatus > a2.ordStatus) true else false
          case _ => (a1: OMSOOrderEntity, a2: OMSOOrderEntity) => true
        } //end of match

        ascendingSort = !ascendingSort
        ordList.appendAll(tempOrdLiBuf.sortWith(sortingAlg))
        target.add(ordWmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Data provider for the table */
  var ldv = new ListDataProvider[OMSOOrderEntity](ordList)
  /* Data view for the table */
  var ordDataView = prepareOrdDataView(ldv)
  ordWmc.add(ordDataView)
  ordWmc.add(new TableClickSelectionBehavior("#ordtable"))
  ordWmc.add(new TableHighlightBehavior("#ordtable"))
  

  /* To handle the page navigation for the table */
  var ordPager = new MSPagingNavigatorWithSizeControl("ordPager", ordDataView, null, true, null, null, null,"OMSOBasePanel")
  ordWmc.add(ordPager)

  val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => { ms.soBtnPnl.enableResendStatus = if(ordList.filter(_.isSelected).size > 0)true else false; target add ms.soBtnPnl.wmc }

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareOrdDataView(ldv: ListDataProvider[OMSOOrderEntity]): DataView[OMSOOrderEntity] = {
    var ordDataView = new DataView[OMSOOrderEntity]("OrdTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[OMSOOrderEntity]) {
        /* Reassign the page size, if user changes the page size*/
        var isPageChanged = false
        var itemsPerPage = getItemsPerPage
        if (pageSize != itemsPerPage) {
          isPageChanged = true
          pageSize = itemsPerPage.toInt
        } //end of page size change check.
        val ordVO = item.getModelObject()

        val ordRowWmc = new RowWMC("ordRowWmc", item)
        item add ordRowWmc
        /* To capture the selected row/object in the data view */
        item.add(new AjaxEventBehavior("onclick") {
          def onEvent(target: AjaxRequestTarget) {
            selectedOrd = ordVO
            populateChildRecords(target, Option(selectedOrd))
          }
        })
        
         /* If order status is non empty then only user can select the check box */
        var cbSelectMSCompSettings = (MSCompSettings(() => true, () => (ms.soBtnPnl.operation.filterSuppCommOrdsForResend(ordVO) || (ordVO.ordStatus == RootAppConstants.STATUS_NOTIFIED && ordVO.articles.exists(ele => (ele.price > 0 || ele.ordQty > 0))))))
        val cbSelect = MSAjaxCheckBox("ordSelect", VarModel(ordVO.isSelected, ordVO.isSelected_=), (target: AjaxRequestTarget) => {
          //UFM-578 enhancement of Web Service to TO for resend functionality
          ms.soBtnPnl.enableResendStatus = (ordVO.isSelected && (ordVO.ordStatus == RootAppConstants.STATUS_EXP||ordVO.ordStatus == RootAppConstants.STATUS_DEL)&&(ordVO.articles.size == ordVO.articles.filter(ele => ((ele.artStatus ==RootAppConstants.STATUS_EXP)|| (ele.artStatus==RootAppConstants.STATUS_DEL))).size))
          /* UFM-789 Enable send order button when Notified order is selected */
          ms.soBtnPnl.enableExportStatus = (ordList.exists(ele => ele.isSelected) && (ordVO.delDay.compareTo(new Date()) >= 0 || DateUtil.isSameDay(new Date(), ordVO.delDay)) && ((ordVO.ordStatus == RootAppConstants.STATUS_NOTIFIED && (ordVO.articles.size == ordVO.articles.filter(eleArt =>(eleArt.artStatus.isEmpty()) || (eleArt.artStatus == RootAppConstants.STATUS_NOTIFY) || (eleArt.artStatus == RootAppConstants.STATUS_NOTIFY_ADD) || (eleArt.artStatus == RootAppConstants.STATUS_NOTIFY_DEL) ||(eleArt.ordQty != 0 && eleArt.price != 0 )).size))))
          target add ms.soBtnPnl.wmc
        }, ordRowWmc)(cbSelectMSCompSettings)

        ordRowWmc.add(getMSLabel("ordNo", VarModel(ordVO.ordNo), ordVO).setVisible(linkMap.get("ordNoLink").get.isVisible))
        ordRowWmc.add(getMSLabel("ordDay", VarModel(DateUtil.formatDate(ordVO.ordDay)), ordVO).setVisible(linkMap.get("ordDayLink").get.isVisible))
        ordRowWmc.add(getMSLabel("delDay", VarModel(DateUtil.formatDate(ordVO.delDay)), ordVO).setVisible(linkMap.get("delDayLink").get.isVisible))
        val editSettings = (MSCompSettings(() => linkMap.get("EditLink").get.isVisible()))
        val editHide = MSWebMarkupContainer("editHide")(editSettings)
        editHide.add(renderOMSODatEditImage("omEdit", item, (ordVO.isDelDayEnabled && !DateUtil.isPastDate(ordVO.delDay) && dcListSize==1  && ((ordVO._articles.filter { ele => ele.suppNo>0 && ele.newOrdNr>0 }.size==0)||(ordVO._articles.filter { ele => ele.suppNo>0 && ele.newOrdNr>0 }.size==ordVO._articles.filter { ele => ele.suppNo>0 && ele.newOrdNr>0 &&(ele.artStatus.equals(RootAppConstants.STATUS_DEL)||ele.artStatus.equals(RootAppConstants.STATUS_PRE_DEL))}.size)))))
        editHide.add(MSAjaxLink("omEdit_Dis", doDisableFunc)(MSCompSettings(() => !(ordVO.isDelDayEnabled && !DateUtil.isPastDate(ordVO.delDay) && dcListSize==1 && ((ordVO._articles.filter { ele => ele.suppNo>0 && ele.newOrdNr>0 }.size==0)||(ordVO._articles.filter { ele => ele.suppNo>0 && ele.newOrdNr>0 }.size==ordVO._articles.filter { ele => ele.suppNo>0 && ele.newOrdNr>0 &&(ele.artStatus.equals(RootAppConstants.STATUS_DEL)||ele.artStatus.equals(RootAppConstants.STATUS_PRE_DEL))}.size)) ), () => false))) 
        ordRowWmc.add(editHide)
        val oldDelDay = if (ordVO.oldDelDay != null) DateUtil.formatDate(ordVO.oldDelDay) else ""
        ordRowWmc.add(getMSLabel("oldDelDay", VarModel(oldDelDay), ordVO).setVisible(linkMap.get("oldDelDayLink").get.isVisible))
        ordRowWmc.add(getMSLabel("suppNo", VarModel(ordVO.suppNo), ordVO).setVisible(linkMap.get("suppNoLink").get.isVisible))
        ordRowWmc.add(getMSLabel("suppName", VarModel(ordVO.suppName), ordVO).setVisible(linkMap.get("suppNameLink").get.isVisible))
        ordRowWmc.add(getMSLabel("dc", VarModel(ordVO.dcNo), ordVO).setVisible(linkMap.get("dcLink").get.isVisible))
        ordRowWmc.add(getMSLabel("ordStatus", VarModel(ordVO.ordStatus), ordVO).setVisible(linkMap.get("ordStatusLink").get.isVisible))

      } //end of populateItem			
    } //end of DataView
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB("OMSOBasePanel")
if(userPreferedRows!=0)pageSize=userPreferedRows
    ordDataView setItemsPerPage (pageSize)
    ordDataView
  } //end of creating a DataView.

  /**
   * To add the button (delete) to the DataView component column.
   */
  def renderOMSODatEditImage(markupid: String, item: Item[OMSOOrderEntity], isEditEnable: Boolean): MSAjaxLink[_] = {
    //Get the model object value and perform deep copy
    val selChild = item.getModelObject()
    val editBtn = MSAjaxLink(markupid, doOpenOMSOEditDialog(selChild), doErrorFunc)(MSCompSettings(() => isEditEnable, () => true))
    editBtn
  } //end of renderOMSODatEditImage

  def doOpenOMSOEditDialog(selEntity: OMSOOrderEntity) = (target: AjaxRequestTarget) => {
    try {
      ms.removeMsg(target)
      val OMSODatEditModal = new OMSODatEditPanel(ms.modal.getContentId, ms.modal, selEntity, this, ms)
      ms.modal.setContent(OMSODatEditModal)
      ms.modal.setInitialWidth(450)
      ms.modal.setInitialHeight(350)
      /* To set the focus component */
      ms.modal.setTitle(ms.getKeyVal("OMSODateEditTitle"))
      target.focusComponent(OMSODatEditModal)
      /* To avoid the Warning "Do you want to navigate away from this page */
      target.appendJavaScript("Wicket.Window.unloadConfirmation = false;")
      ms.modal.show(target)
    } catch { case e: Throwable => log.error("",e) }
  }
  
  
   
  
   def callModalPanelArt(target: AjaxRequestTarget, selectedRow: OMSOArticleEntity): Unit = {
    log.debug("Add article Modal Panel  called......")
    try {
       ms.removeMsg(target)
      val supSrchPanel = new OMSOSuppSearchPanel(ms.modal.getContentId(),ms.modal, ms,selectedOrd,this,selectedRow)
       supSrchPanel.doSupSrchExecute(target)
       // OMSOSuppSearchPanel(id: String, var modal: MSModalWindow, var ms: OMScreen,var modalEnty: OMSOOrderEntity, parent: OMSOBasePanel,var  fltrEnty:OMSOArticleEntity )
       ms.modal.setContent(supSrchPanel)
      ms.modal.setInitialWidth(600)
      ms.modal.setInitialHeight(325)
      /* To set the focus component */
      ms.modal.setTitle("Supplier Search Panel")
      target.focusComponent(supSrchPanel)
      /* To avoid the Warning "Do you want to navigate away from this page */
      target.appendJavaScript("Wicket.Window.unloadConfirmation = false;")
      ms.modal.show(target)
      log.debug("Do show Add Supplier view")
    } catch { case e: Throwable => log.error("Add Article callModalPanel failed..."); throw e }

  }
 
  /**
   * To edit the existing Delivery Date
   */
  def isOtherChangesExist(target: AjaxRequestTarget, editedDefEnty: OMSOOrderEntity): Boolean = {
    var result = false
    try {
      if (editedDefEnty != null) {
        val ordList = ms.soPnl.ordList.filter(ord => ((ord.ordNo != editedDefEnty.ordNo && ord.getChangeType == StateChangeType.UPDATE) || ord.articles.filter(_.hasStateChanged()).size > 0))
        if (!ordList.isEmpty) result = true 
      }
    } catch {
      case e: Exception => {
        log.error("isOtherChangesExist failed, reason:" ,e)
      }

    } //end of try
    result
  } //end of isOtherChangesExist

  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: OMSOOrderEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = (
        this.add(
          entity.isChanged match {
            case true => getMaroonBoldAttModifier()
            case _ => getBlackAttModifier()
          }))
    } //end of MSLabel

    msLbl
  } //getMSLabel

  /**
   * To set the red color font to unselected row.
   */
  def getMaroonBoldAttModifier(): AttributeModifier = {
    var style = "color:maroon;font-weight:bold;"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   * To set the blue color font to selected row.
   */
  def getBlackAttModifier(): AttributeModifier = {
    var style = "color:black;"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   * To populate the child records in the view.
   */
  def populateChildRecords(target: AjaxRequestTarget, ordEnty: Option[OMSOOrderEntity]) = {
    log.debug("Make this method abstract and populate the childs in sub class.")
  }

  /**
   * To get the entity data from db/glue, based on the given criteia.
   */
  def getEntityData() = readGlue.getOrders()

  /**
   * To know whether the data exists or not.
   */
  def doCheckEmptyStatus() = if (ordList.size > 0) ms.setVisibilityStatus(true) else ms.setVisibilityStatus(false)

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the ordForm!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(ordForm, "onblur");

}//end of class.