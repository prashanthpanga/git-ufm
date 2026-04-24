package net.metrosystems.ufm.generalparameter.comp

import scala.collection.JavaConversions.bufferAsJavaList
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import scala.collection.mutable.{ HashMap, ListBuffer, ListMap }
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.link.MSIndicatingAjaxSortLink
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.ufm.generalparameter.entity.SalesLineEntity
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.generalparameter.entity.OrderReportsEntity
import java.sql.Types
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import net.metrosystems.ufm.generalparameter.entity.DCSupplierTabGlue
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.util.UFMUtils
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.util.StateChange
import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.ufm.generalparameter.service.DCSupplierService
import net.metrosystems.ufm.generalparameter.web.DCSupplierWeb
import net.metrosystems.ufm.mms.service.MMSStoreService
import net.metrosystems.base.web.component.checkbox.MSCheckBox

object DCSupplierTabPanel {
  def apply(id: String, isAdmin: Boolean, parent: GeneralParameter) = {
    new DCSupplierTabPanel(id, isAdmin, parent)
  }
}

class DCSupplierTabPanel(id: String, isAdmin: Boolean, parent: GeneralParameter) extends Panel(id) with ButtonAction {
  //var newDC = new DCSupplierEntity(None, None, None)

  var selectedDCSupplier: DCSupplierWeb = DCSupplierWeb()
  @SpringBean
  var dcSupplierService: DCSupplierService = _
  @SpringBean
  var mmsStoreService: MMSStoreService = _
  var pageSize=10
  val generalParameterTab = parent

  var sortingColumn = "DCNameLink"
  var ascendingSort = true
  val _masterList: ListBuffer[DCSupplierWeb] = new ListBuffer()
  var temporaryListBuffer = new ListBuffer[DCSupplierWeb]
  var deletedList = new ListBuffer[DCSupplierWeb]
  _masterList.appendAll(getEntityData)

  val dcSupplierForm = new Form("DCTabForm")

  this add (dcSupplierForm)
  dcSupplierForm.setOutputMarkupId(true)

  val mainWebMarkupContainer = new WebMarkupContainer("mainwmc")
  mainWebMarkupContainer.setOutputMarkupId(true)
  dcSupplierForm.add(mainWebMarkupContainer)
  
  
  val dcClosesOnWmc = new WebMarkupContainer("dcClosesOnWmc")
  dcClosesOnWmc.setOutputMarkupId(true)
  dcClosesOnWmc.setOutputMarkupPlaceholderTag(true)

  val dcSatSunHoliWmc = new WebMarkupContainer("dcSatSunHoliWmc")
  dcSatSunHoliWmc.setOutputMarkupId(true)
  dcSatSunHoliWmc.setOutputMarkupPlaceholderTag(true)
   
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();

  /* Add the model window */
  val modal: MSModalWindow = new MSModalWindow("modal")
  dcSupplierForm add modal

  /* Data provider for the table */
  var listDataProvider = new ListDataProvider[DCSupplierWeb](_masterList)
  var dcView = prepareDataView(listDataProvider)

  mainWebMarkupContainer add dcView
  mainWebMarkupContainer add new MSPagingNavigatorWithSizeControl("pager", dcView, null, true, null, null, null,this.getClass.getSimpleName)
  mainWebMarkupContainer add createIndicatingAjaxLink("DCNumberLink", linkMap, classOf[Int])
  mainWebMarkupContainer add createIndicatingAjaxLink("DCNameLink", linkMap, classOf[String])
  mainWebMarkupContainer add createIndicatingAjaxLink("DCStoreNumberLink", linkMap, classOf[String])
  mainWebMarkupContainer add createIndicatingAjaxLink("aggregateStasLink", linkMap, classOf[Int])
  mainWebMarkupContainer add createIndicatingAjaxLink("StasBcLink", linkMap, classOf[Boolean])
  dcClosesOnWmc add createIndicatingAjaxLink("dcClosesOnLink", linkMap, classOf[Int])
  dcSatSunHoliWmc add createIndicatingAjaxLink("DCSatDayLink", linkMap, classOf[Boolean])
  dcSatSunHoliWmc add createIndicatingAjaxLink("DCSunDayLink", linkMap, classOf[Boolean])
  dcSatSunHoliWmc add createIndicatingAjaxLink("DCHolidayLink", linkMap, classOf[Boolean])
  mainWebMarkupContainer add createIndicatingAjaxLink("DCEditLink", linkMap, classOf[Int])
  mainWebMarkupContainer add createIndicatingAjaxLink("DCDeleteLink", linkMap, classOf[Int])
  setOutputMarkupId(true)
   mainWebMarkupContainer.add(dcClosesOnWmc)
  mainWebMarkupContainer.add(dcSatSunHoliWmc)

  def getEntityData: List[DCSupplierWeb] = {
    dcSupplierService.doLoadAll.sortWith(getSortingAlgorithm).map(dcSupplier => DCSupplierWeb(dcSupplier))
  }

  def getSortingAlgorithm = {
    var sortingAlg = sortingColumn match {
      case ("DCNumberLink") if ascendingSort => (a1: DCSupplier, a2: DCSupplier) => a1.supplierNumber.compareTo(a2.supplierNumber) < 0
      case ("DCNumberLink") => (a1: DCSupplier, a2: DCSupplier) => a1.supplierNumber.compareTo(a2.supplierNumber) > 0
      case ("DCStoreNumberLink")if ascendingSort  => (a1: DCSupplier, a2: DCSupplier) => a1.storeNumber.compareTo(a2.storeNumber) < 0
      case ("DCStoreNumberLink") => (a1: DCSupplier, a2: DCSupplier) => a1.storeNumber.compareTo(a2.storeNumber) > 0
      case ("DCNameLink") if ascendingSort => (a1: DCSupplier, a2: DCSupplier) => a1.supplierName.compareTo(a2.supplierName) < 0
      case ("DCNameLink") => (a1: DCSupplier, a2: DCSupplier) => a1.supplierName.compareTo(a2.supplierName) > 0
      case ("aggregateStasLink") if ascendingSort => (a1: DCSupplier, a2: DCSupplier) => a1.aggregateStas.compareTo(a2.aggregateStas) < 0
      case ("aggregateStasLink") => (a1: DCSupplier, a2: DCSupplier) => a1.aggregateStas.compareTo(a2.aggregateStas) > 0
      case ("StasBcLink") if ascendingSort => (a1: DCSupplier, a2: DCSupplier) => a1._stasBc.compareTo(a2._stasBc) < 0
      case ("StasBcLink") => (a1: DCSupplier, a2: DCSupplier) => a1._stasBc.compareTo(a2._stasBc) > 0
      case ("DCSatDayLink") if ascendingSort => (a1: DCSupplier, a2: DCSupplier) => a1._dcSatday.compareTo(a2._dcSatday) < 0
      case ("DCSatDayLink") => (a1: DCSupplier, a2: DCSupplier) => a1._dcSatday.compareTo(a2._dcSatday) > 0
      case ("DcSunDayLink") if ascendingSort => (a1: DCSupplier, a2: DCSupplier) => a1._dcSunday.compareTo(a2._dcSunday) < 0
      case ("DcSunDayLink") => (a1: DCSupplier, a2: DCSupplier) => a1._dcSunday.compareTo(a2._dcSunday) > 0
      case ("DCHolidayLink") if ascendingSort => (a1: DCSupplier, a2: DCSupplier) => a1._dcHoliday.compareTo(a2._dcHoliday) < 0
      case ("DCHolidayLink") => (a1: DCSupplier, a2: DCSupplier) => a1._dcHoliday.compareTo(a2._dcHoliday) > 0

      case _ => (a1: DCSupplier, a2: DCSupplier) => true
    } //end of match
    sortingAlg
  }

  /* To handle ajax links click operation*/
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        temporaryListBuffer.clear();
        temporaryListBuffer.appendAll(_masterList)
        _masterList.clear
        if (sortingColumn == this.getId()) {
          ascendingSort = !ascendingSort
        } else {
          ascendingSort = true
        }
        sortingColumn = this.getId()
        _masterList.appendAll(temporaryListBuffer.sortWith(getSortingAlgorithm))
        target.add(mainWebMarkupContainer)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Data view for the table */
  mainWebMarkupContainer.add(dcView)
  mainWebMarkupContainer.add(new TableClickSelectionBehavior("#dctable"))
  mainWebMarkupContainer.add(new TableHighlightBehavior("#dctable"))

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareDataView(ldv: ListDataProvider[DCSupplierWeb]): DataView[DCSupplierWeb] = {
    var dcDataView = new DataView[DCSupplierWeb]("DCReportsTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[DCSupplierWeb]) {
        val entity = item.getModelObject()
        val wmc = new RowWMC("wmc", item)

        item add wmc
        val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => {
          parent.buttonPanel.setBtnEnabled(true, target)
        }
        /* Wicket binding and column binding value object */
        wmc.add(new MSLabel("dcNumber", VarModel(entity.supplierNumber)).setVisible(true))
        wmc.add(new MSLabel("dcName", VarModel(entity.supplierName)).setVisible(true))
        wmc.add(new MSLabel("dcStoreNumber", VarModel(entity.storeNumberString)).setVisible(true))
        var aggregateStas = MSAjaxCheckBox("aggregateStasRecord", VarModel(entity.aggregateStas, entity.aggregateStas_=),
         ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("aggregateStasLink").get.isVisible, ()=>isAdmin)}
        var stasCheck = MSAjaxCheckBox("stasBcCheck", VarModel(entity.stasBc, entity.stasBc_=),
         ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("StasBcLink").get.isVisible, ()=>isAdmin)}
        
        
        val dcClosesrowWmc = new WebMarkupContainer("dcClosesRowWmc")
        dcClosesrowWmc.setOutputMarkupId(true)
        dcClosesrowWmc.setOutputMarkupPlaceholderTag(true)
        
        var DcSatDay = MSAjaxCheckBox("dcSatday", VarModel(entity.dcSatday,entity.dcSatday_=),
         ajaxCheckBoxFunct, dcClosesrowWmc){MSCompSettings(()=>linkMap.get("aggregateStasLink").get.isVisible, ()=>isAdmin)}
        DcSatDay.setEnabled(true)
        
        var DcSunDay = MSAjaxCheckBox("dcSunday", VarModel(entity.dcSunday,entity.dcSunday_=),
         ajaxCheckBoxFunct, dcClosesrowWmc){MSCompSettings(()=>linkMap.get("aggregateStasLink").get.isVisible, ()=>isAdmin)}
        DcSunDay.setEnabled(true)
        
        var DcHoliday = MSAjaxCheckBox("dcHoliday", VarModel(entity.dcHoliday,entity.dcHoliday_=),
         ajaxCheckBoxFunct, dcClosesrowWmc){MSCompSettings(()=>linkMap.get("aggregateStasLink").get.isVisible, ()=>isAdmin)}
        DcHoliday.setEnabled(true)
        wmc.add(dcClosesrowWmc)
        
        wmc.add(renderEditImage("EditButton", item))
        wmc.add(renderDelImage("DelButton", item))
      }
    } //end of DataView
/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=parent.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
    dcDataView setItemsPerPage (pageSize)
    dcDataView
  } //end of creating a DataView.

  override def onSaveClick(target: AjaxRequestTarget) {
    try {
      /* If valid input/entity send it for save */
      var userId = parent.rtSession.userId
      if (userId.length() > 12) {
        userId = userId.substring(0, 12)
      }
      _masterList.appendAll(deletedList)
      val listToPersist = _masterList.filter(_.hasStateChanged).toList
      dcSupplierService.doSync(listToPersist, userId)
      doRefresh(target)
      parent.showInfoMsg(parent.getKeyVal("masterData.generalParameter.dcTab.buttonPanel.save.success") , target)
    } catch {
      case e: Throwable => {
        parent.showErrorMsg(parent.getKeyVal("masterData.generalParameter.dcTab.buttonPanel.save.error") + ":" + e.getMessage(), target)        
      } //end of case
    } finally {
      deletedList.clear()
    }
  } //end of save click

  /**
   * Method to respond for button panel cancel.
   */
  override def onCancelClick(target: AjaxRequestTarget) {
    try {
      deletedList.clear()
      doRefresh(target)
    } catch {
      case e: Throwable => {
        parent.showErrorMsg(parent.getKeyVal("masterData.generalParameter.dcTab.buttonPanel.reload.error") + ":" + e.getMessage(), target)
      }
    }
  } //end of cancel click.

  def doRefresh(target: AjaxRequestTarget) {
    generalParameterTab.removeMsg(target)
    parent.btnPanel.setBtnEnabled(false, target)
    _masterList.clear()
    _masterList.appendAll(getEntityData)
    target add mainWebMarkupContainer
  }

  /**
   * To add the button (edit) to the DataView component column.
   */
  def renderEditImage(markupid: String, item: Item[DCSupplierWeb]): MSAjaxLink[_] = {
    val ajButton = MSAjaxLink(markupid,
      (target: AjaxRequestTarget) => {
        selectedDCSupplier = UFMUtils.deepCopy(item.getModelObject())
        

        val modalpanel = new DCSupplierModalPanel(modal.getContentId, modal, DCSupplierTabPanel.this, true)
        modal.setContent(modalpanel)
        modal.setInitialWidth(550)
        modal.setInitialHeight(300)
        modal.setTitle(parent.getKeyVal("masterData.generalParameter.dcTab.editDc.edit.windowName"))
        //if there is a storeNumber then load the corresponding store name for the user
        try{
        if (selectedDCSupplier.storeNumber != 0) {
          val storeName = mmsStoreService.findStoreById(selectedDCSupplier.storeNumber)
          if(storeName != None) selectedDCSupplier._storeName = storeName.get.storeName
        }else{
          selectedDCSupplier._storeNumber=None
        }
        }catch{
          case ex:Exception => //Nothing to do}
        }

        /* To set the focus component - you can only modify the DC name*/
        target.focusComponent(modalpanel.dcNameTextField)

        /* To avoid the Warning "Do you want to navigate away from this page */
        target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
        modal.show(target)
        target.add(mainWebMarkupContainer)
      })(MSCompSettings(() => true,() => true))
//    ajButton setEnabled true
    ajButton
  } //end of renderImage

  /**
   * To add the button (delete) to the DataView component column.
   */
  def renderDelImage(markupid: String, item: Item[DCSupplierWeb]): MSAjaxLink[_] = {
    val deleteButtonOnClick = (target: AjaxRequestTarget) => {

        var deleted = true
        val params = new HashMap[String, String]()
        params.put("supplierId", item.getModelObject._supplierNumber.get.toString)

        if (item.getModelObject().getChangeType == StateChangeType.ADD) {
          _masterList.-=(item.getModelObject())

        } else {
          try {
            if (dcSupplierService.isDCSupplierNotUsed(item.getModelObject)) {
              val element = _masterList.find(_._dcSupplierId == item.getModelObject()._dcSupplierId)
              // state for this will be used at sync time
              element.get.setChangeType(StateChangeType.DELETE)
              deletedList.+=(element.get)
              _masterList.-=(element.get)
              parent.btnPanel.setBtnEnabled(true, target)
            } else {
              deleted = false
              parent.showErrorMsg(parent.getKeyValue("masterData.generalParameter.dcTab.delete.error", params), target)
              parent.btnPanel.setBtnEnabled(true, target)
              parent.btnPanel.setBtnCancelEnabledExclusive(true)
            }

          } catch {
            case t: Throwable => {
              deleted = false
              log.error("An error has occured while checking if a DC can be deleted: ", t)
              parent.showErrorMsg(parent.getKeyVal("masterData.generalParameter.dcTab.buttonPanel.save.error") + ":" + t.getMessage(), target)
            }
          }
        }

        if (deleted) {
          generalParameterTab.showInfoMsg(parent.getKeyValue("masterData.generalParameter.dcTab.delete.success", params), target)
        }
        target.add(mainWebMarkupContainer)
      }
    val deleteButton = MSAjaxLink(markupid, deleteButtonOnClick)(MSAjaxSettings(ConfirmationListener(parent, "deleteConfirmation"),MSCompSettings(() => true, () => true)))    
    deleteButton
  }

  //end of renderImage
  var addDCsButton = MSAjaxLink("AddDC",
    (target: AjaxRequestTarget) => {
      /* To open a model dialog */
      try {
        parent.removeMsg(target)
        selectedDCSupplier = DCSupplierWeb()
        val modalpanel = new DCSupplierModalPanel(modal.getContentId, modal, DCSupplierTabPanel.this, false)
        modal.setContent(modalpanel)
        modal.setInitialWidth(550)
        modal.setInitialHeight(300)
        modal.setTitle(parent.getKeyVal("masterData.generalParameter.dcTab.editDc.add.windowName"))

        /* To set the focus component */
        //it is possible to edit the DC number only in ADD mode
        target.focusComponent(modalpanel.dcNumberTextField)
        //if there is a storeNumber then load the corresponding store name for the user
        if (selectedDCSupplier.storeNumber != 0) {
          selectedDCSupplier._storeName = mmsStoreService.findStoreById(selectedDCSupplier.storeNumber).get.storeName
        }

        /* To avoid the Warning "Do you want to navigate away from this page */
        target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
        modal.show(target)

      } catch {
        case e: Throwable => log.error("Dc add operation failed, due to: ",e)
      }
    } //end of onClick
  )
  mainWebMarkupContainer add addDCsButton

  def addNewDC(target: AjaxRequestTarget): Boolean = {
    var isAdded = false
    try {
      if (!_masterList.exists(_.supplierNumber == selectedDCSupplier.supplierNumber)) {

        var newDC = new DCSupplierWeb(None, selectedDCSupplier._supplierName, selectedDCSupplier._supplierNumber, selectedDCSupplier._storeNumber, selectedDCSupplier._storeName,selectedDCSupplier._aggregateStas,selectedDCSupplier._stasBc,selectedDCSupplier._dcSatday,selectedDCSupplier._dcSunday,selectedDCSupplier._dcHoliday)
        newDC.changeType = StateChangeType.ADD
        _masterList.prepend(UFMUtils.deepCopy(newDC))
        temporaryListBuffer.clear();
        temporaryListBuffer.appendAll(_masterList)
        _masterList.clear
        _masterList.appendAll(temporaryListBuffer.sortWith(getSortingAlgorithm))
        target.add(mainWebMarkupContainer)
        isAdded = true

        parent.btnPanel.setBtnEnabled(true, target)
      } else {
        var params = new HashMap[String, String]()
        params.put("supplierId", selectedDCSupplier.supplierNumber.toString)
        parent.showErrorMsg(parent.getKeyValue(
          "masterData.generalParameter.dcTab.editDc.addSupplier.supplierAlreadyAdded", params), target)
      }
    } catch {
      case e: Throwable => log.error("ADD DC supplier failed, reason:" ,e)
    }

    isAdded
  }

  def editDC(target: AjaxRequestTarget) = {
    var isEdited = false
    try {
      _masterList.find(dcInList => dcInList.supplierNumber == selectedDCSupplier.supplierNumber)
        .map(_.supplierName_(selectedDCSupplier.supplierName))
           _masterList.find(dcInList => dcInList.supplierNumber == selectedDCSupplier.supplierNumber)
        .map(_.storeNumber_(selectedDCSupplier.storeNumber))
       _masterList.find(dcInList => dcInList.supplierNumber == selectedDCSupplier.supplierNumber)
      .map(_.aggregateStas=selectedDCSupplier.aggregateStas)
       _masterList.find(dcInList => dcInList.supplierNumber == selectedDCSupplier.supplierNumber)
      .map(_.stasBc=selectedDCSupplier.stasBc)
         _masterList.find(dcInList => dcInList.supplierNumber == selectedDCSupplier.supplierNumber)
        .map(_._dcSatday_=(selectedDCSupplier._dcSatday))
           _masterList.find(dcInList => dcInList.supplierNumber == selectedDCSupplier.supplierNumber)
        .map(_._dcSunday_=(selectedDCSupplier._dcSunday))
           _masterList.find(dcInList => dcInList.supplierNumber == selectedDCSupplier.supplierNumber)
        .map(_._dcHoliday_=(selectedDCSupplier._dcHoliday))

      target.add(mainWebMarkupContainer)
      parent.btnPanel.setBtnEnabled(true, target)
      isEdited = true
    } catch {
      case e: Throwable => log.error("Edit DC supplier failed, reason:" ,e)
    }
    isEdited
  }
}