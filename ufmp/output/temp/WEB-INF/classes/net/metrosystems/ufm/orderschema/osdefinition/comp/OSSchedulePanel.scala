package net.metrosystems.ufm.orderschema.osdefinition.comp

import scala.collection.JavaConversions._
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.basic.Label
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.form.Button
import org.apache.wicket.markup.html.panel.FeedbackPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.link.MSIndicatingAjaxSortLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.orderschema.entity.OSStoreEntity
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.wmc.RowWMC
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.component.label.MSLabel
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.ufm.orderschema.entity.OSStoreEntity
import net.metrosystems.ufm.orderschema.entity.OSStoreEntity
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.model.IModel
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.ufm.orderschema.entity.OSCalendarEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.generalparameter.comp.CreatePuarPanel
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.ufm.orderschema.entity.OSGroupDefEntity
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.orderschema.entity.OSGlue
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import java.util.Date
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.component.util.MSCompSettings
import java.util.Calendar
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import net.metrosystems.base.util.StateChangeType
import scala.collection.mutable.ListMap
import net.metrosystems.base.util.HolidayUtil
import net.metrosystems.ufm.generalparameter.entity.SteeringParamTabGlue
import net.metrosystems.ufm.orderschema.entity.OSStoreEntity
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.behavior.AttributeAppender

object OSSchedulePanel {
  def apply(id: String, mainScreen: OSDetailsScreen) = {
    new OSSchedulePanel(id, mainScreen)
  }
}

@serializable
class OSSchedulePanel(id: String, val mainScreen: OSDetailsScreen) extends Panel(id) {

  /* Create the required list buffers one for model for usage of sorting  */
  var parentList = new ListBuffer[OSStoreEntity]()
  var tempParentLiBuf: ListBuffer[OSStoreEntity] = new ListBuffer()
  var selectedParent: OSStoreEntity = if (parentList.size > 0) parentList(0) else getNewOSStoreEntity()
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat
  //  val mainScreen = maScreen
  /* To get the status of selected date */
  mainScreen.determinePageParam

  var selGroup = mainScreen.selGroup
  val selFilter = Option(mainScreen.getSelFilterEntity(true))
  val selValidFrom = selFilter match { case Some(x) => selFilter.get.validFrom; case _ => DateUtil.getNextDayDate() }
  val osGlue = new OSGlue(selFilter)
  var canEnable = !mainScreen.isCurrentDt
  log.debug(" IS CURRENT DATE CHECK in OSSchedulePanel" + mainScreen.isCurrentDt)

  var currPuarPage = 1
  var pageSize = 20

  /* To load the initial data */
  loadInitialData()

  /* Load the child model object */
  var modalStEnty: OSStoreEntity = if (parentList.size > 0) parentList(0) else getNewOSStoreEntity()

  val modal: MSModalWindow = new MSModalWindow("addOrEditModal")
  this add modal

  this.setOutputMarkupId(true)

  /* Create the respective containers */
  val mainWmc = new WebMarkupContainer("mainwmc")
  mainWmc.setOutputMarkupId(true)
  mainWmc.setOutputMarkupPlaceholderTag(true)
  this.add(mainWmc)

  val storeWmc = new WebMarkupContainer("storeWmc")
  storeWmc.setOutputMarkupId(true)
  mainWmc.add(storeWmc)

  val selParentModel = VarModel(selectedParent, selectedParent_=)
  //QC 18304
  val selValidFromDate = {
    val selOSDefValidFrom  = mainScreen.selGroup.getSelectedDef().map(_.validFrom).getOrElse(new Date())
    val result = if(DateUtil.isFutureDate(selOSDefValidFrom)) selOSDefValidFrom else selValidFrom
    result
  } 

  val osCalendar: OSCalendar = new OSCalendar("ScheduleComp", selParentModel, mainScreen, selValidFromDate,
    () => (mainScreen.selGroup.getSelectedDef().map(_.validFrom).getOrElse(new Date())),
    () => (mainScreen.selGroup.getSelectedDef().map(_.validTill).getOrElse(DateUtil.getShiftedDay(new Date(), 365))),
    mainScreen.MODE_DISPLAY)
  osCalendar.setOutputMarkupId(true)

  mainWmc.add(osCalendar)

  /* Create table header List */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();

  var isAllSelected = false
  
  MSAjaxCheckBox("headcheck", VarModel(isAllSelected, 
      (bool: Boolean) => { isAllSelected_=(bool); parentList.foreach(_.isSelected_=(isAllSelected)) }), (target: AjaxRequestTarget) => { target add storeWmc },  storeWmc)  

  //storeWmc add createIndicatingAjaxLink("SelectLink", linkMap, classOf[Int])
  storeWmc add createIndicatingAjaxLink("StoreIDLink", linkMap, classOf[Int])
  storeWmc add createIndicatingAjaxLink("LeadTime1Link", linkMap, classOf[Int])
  storeWmc add createIndicatingAjaxLink("LeadTime2Link", linkMap, classOf[Int])
  storeWmc add createIndicatingAjaxLink("EditScheduleLink", linkMap, classOf[Int])

  var conMsg = mainScreen.getKeyVal("deleteConfirmation")
  var osgdScheduleDeleteSuccess = "osgdScheduleDeleteSuccess"
  conMsgPreparation

  def conMsgPreparation(): Unit = {
    try {
      var slLevel = false
      var strLevel = false
      val selDefOption = selGroup.getSelectedDef()
      if (selDefOption != None) {
        val stores = selDefOption.get.osStores.filter(_.isSelected)
        stores.foreach(ele => {
          ele.bkz.isEmpty match {
            case true => slLevel = true
            case false => strLevel = true
          }
        })
        if (strLevel && slLevel) {
          conMsg = mainScreen.getKeyVal("deleteConfirmationSlAndStrLevel")
          osgdScheduleDeleteSuccess = "osgdScheduleSLAndStrLevelDeleteSuccess"
        } else if (strLevel) {
          conMsg = mainScreen.getKeyVal("deleteConfirmationStrLevel")
          osgdScheduleDeleteSuccess = "osgdScheduleStrLevelDeleteSuccess"
        } else if (slLevel) {
          conMsg = mainScreen.getKeyVal("deleteConfirmationSlLevel")
          osgdScheduleDeleteSuccess = "osgdScheduleSLLevelDeleteSuccess"
        } else {
          conMsg = mainScreen.getKeyVal("deleteConfirmation")
          osgdScheduleDeleteSuccess = "osgdScheduleDeleteSuccess" 
        }
      }
    } catch {
      case e: Throwable => log.error("" ,e)
    }
  }

  /* To handle ajax links click operation*/
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        /* Clear and append the existing mainScreen list to temp list*/
        tempParentLiBuf.clear(); tempParentLiBuf.appendAll(parentList)
        parentList.clear
        var sortingAlg = this.getId() match {
          //case ("SelectLink") if ascendingSort => (a1: OSStoreEntity, a2: OSStoreEntity) => { if (a1.isSelected) true else  !a2.isSelected }
          //case ("SelectLink") => (a1: OSStoreEntity, a2: OSStoreEntity) => { if (a2.isSelected) true else  !a1.isSelected }
          case ("StoreIDLink") if ascendingSort => (a1: OSStoreEntity, a2: OSStoreEntity) => {
            (a1.bkz.asInstanceOf[Option[Int]].getOrElse(0) < a2.bkz.asInstanceOf[Option[Int]].getOrElse(0))
          }
          case ("StoreIDLink") => (a1: OSStoreEntity, a2: OSStoreEntity) => {
            (a1.bkz.asInstanceOf[Option[Int]].getOrElse(0) > a2.bkz.asInstanceOf[Option[Int]].getOrElse(0))
          }
          case ("LeadTime1Link") if ascendingSort => (a1: OSStoreEntity, a2: OSStoreEntity) => if (a1.LT1.getOrElse(0) < a2.LT1.getOrElse(0)) true else false
          case ("LeadTime1Link") => (a1: OSStoreEntity, a2: OSStoreEntity) => if (a1.LT1.getOrElse(0) > a2.LT1.getOrElse(0)) true else false
          case ("LeadTime2Link") if ascendingSort => (a1: OSStoreEntity, a2: OSStoreEntity) => if (a1.LT2.getOrElse(0) < a2.LT2.getOrElse(0)) true else false
          case ("LeadTime2Link") => (a1: OSStoreEntity, a2: OSStoreEntity) => if (a1.LT2.getOrElse(0) > a2.LT2.getOrElse(0)) true else false
          case _ => (a1: OSStoreEntity, a2: OSStoreEntity) => true
        } //end of match

        ascendingSort = !ascendingSort
        parentList.appendAll(tempParentLiBuf.sortWith(sortingAlg))
        target.add(storeWmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Data provider & Data View  for the table */
  var ldvStores = new ListDataProvider[OSStoreEntity](parentList)
  var storeDataView = prepareStoreDataView(ldvStores)

  storeWmc.add(storeDataView)
  /* To handle the page navigation for the table */
  var storePager = new MSPagingNavigatorWithSizeControl("StorePager", storeDataView, null, true, null, null, null,this.getClass.getSimpleName)
  storeWmc.add(storePager)
//  storeWmc.add(new TableClickSelectionBehavior("#slTable", "", ""))
  storeWmc.add(new TableClickSelectionBehavior("#slTable"))
  storeWmc.add(new TableHighlightBehavior("#slTable"))

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareStoreDataView(ldv: ListDataProvider[OSStoreEntity]): DataView[OSStoreEntity] = {
    var puarDataView = new DataView[OSStoreEntity]("StoreTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[OSStoreEntity]) {
        /* Reassign the page size, if user changes the page size*/
        var isPageChanged = false
        var itemsPerPage = getItemsPerPage
        if (pageSize != itemsPerPage) {
          isPageChanged = true
          pageSize = itemsPerPage.toInt
        } //end of page size change check.
        val osStEnty = item.getModelObject()

        val wmc = new RowWMC("StoreRowWmc", item)
        item add wmc
        /* To capture the selected row/object in the data view */
        wmc.add(new AjaxEventBehavior("onclick") {
          def onEvent(target: AjaxRequestTarget) {
            selectedParent = osStEnty
            selParentModel.setObject(osStEnty)
            target.add(osCalendar)
          }
        })

        /* Wicket binding and column binding value object */
        //wmc.add(new MSLabel("SL", VarModel(osStEnty.hier_lfd)).setVisible(linkMap.get("SelectLink").get.isVisible))               
        val cbSelectST = MSAjaxCheckBox("STSelect", VarModel(osStEnty.isSelected, osStEnty.isSelected_=), ajaxSelectSTCheckboxFunct)
        cbSelectST.add(new AttributeAppender("onclick", "this.parentNode.parentNode.click();"));
        wmc.add(cbSelectST);
        wmc.add(new MSLabel("StoreID", VarModel(osStEnty.bkz, osStEnty.bkz_=, (s: String) => Option(s.toInt))).setVisible(linkMap.get("StoreIDLink").get.isVisible))
        wmc.add(new MSLabel("LeadTime1", VarModel(osStEnty.LT1, osStEnty.LT1_=, (s: String) => Option(s.toInt))).setVisible(linkMap.get("LeadTime1Link").get.isVisible))
        wmc.add(new MSLabel("LeadTime2", VarModel(osStEnty.LT2, osStEnty.LT2_=, (s: String) => Option(s.toInt))).setVisible(linkMap.get("LeadTime2Link").get.isVisible))
        wmc.add(renderScheduleEditImage("EditStoreSchedule", osStEnty).setVisible(linkMap.get("EditScheduleLink").get.isVisible))
      } //end of populateItem			
    } //end of DataView
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainScreen.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
if(userPreferedRows!=0)pageSize=userPreferedRows
    puarDataView setItemsPerPage (pageSize)
    puarDataView
  } //end of creating a DataView.
  
  def resetCalendar():Unit = {
    selectedParent = if (parentList.size > 0) parentList(0) else getNewOSStoreEntity()
    selParentModel.setObject(selectedParent)
  }

  /**
   * To render the edit button of schedule record and if user clicks on it
   * it will open edit dialog of a selected schedule from the mainScreen list.
   */
  def renderScheduleEditImage(markupid: String, osStEnty: OSStoreEntity): MSAjaxLink[_] = {
    val ajButton = MSAjaxLink(markupid,
      (target: AjaxRequestTarget) => {
        /* To open a model dialog, for edit operation. */
        try {
          if (selGroup.isValidRangeDef()) {
            selectedParent = osStEnty
            selParentModel.setObject(osStEnty)
            mainScreen.removeMsg(target)
            var selParCopy = UFMUtils.deepCopy(selParentModel.getObject());
            val newModel = VarModel(selParCopy)
            val modalpanel = new OSAddSchedulePanel(newModel, modal.getContentId, OSSchedulePanel.this, mainScreen.MODE_EDIT, modal)
            modal.setContent(modalpanel)
            modal.setInitialWidth(750)
            modal.setInitialHeight(430)
            modal.setTitle(mainScreen.getKeyVal("editScheduleTitle"))

            /* To set the focus component */
            target.focusComponent(modalpanel.cbStoreGroup)

            /* To avoid the Warning "Do you want to navigate away from this page */
            target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
            modal.show(target)
          } else {
            mainScreen.showInfo("osDefOperationNotPossible", target)
          }
        } catch {
          case e: Throwable => log.error("" ,e)
        }
      }, //end of onClick
      (target: AjaxRequestTarget) => {})
    ajButton
  } //end renderPuarDelImage

  val ajaxSelectSTCheckboxFunct = (target: AjaxRequestTarget) => {
    log.debug("Check box is selected.")
    conMsgPreparation
    target.add(deleteSchedule)
  }

  /**
   * To reload the schedule with new list of OSStoreEntity
   */
  def reloadSchedule(osdStLi: ListBuffer[OSStoreEntity], target: AjaxRequestTarget): Unit = {
    try {
      parentList.clear()
      parentList.appendAll(osdStLi.sortWith((a, b) => (a.bkz.getOrElse(0) < b.bkz.getOrElse(0))))
      target.add(storeWmc)

      /* To reload the child records */
      reloadChildRecords
      target.add(osCalendar)
      //target.add(osCalendar.orderdayWmc)
    } catch {
      case e: Throwable => log.error("Unable to reload the schedule" ,e)
    }
  } //end of reloadArticles 

  /**
   * To reload the data by responding the refresh button.
   */
  def doRefresh(target: AjaxRequestTarget) = {
    try {
      mainScreen.removeMsg(target)
      var selDefOption = selGroup.getSelectedDef()
      if (selDefOption != None) {
        val orgDef = selDefOption.get

        /* Set the glue (which is having filter) to the OSGroupDefEntity */
        orgDef.osGlue_=(osGlue)

        orgDef.reloadOsStores()
        reloadSchedule(orgDef.osStores, target)
        conMsgPreparation
      }
    } catch {
      case e: Exception => log.error("Unable to refresh the article data, " ,e)
    }
  } //end of doRefresh

  /**
   * To reload the child records, in refresh.
   * target needs to be added in calling function.
   */
  def reloadChildRecords(): Unit = {
    /* Reload the child records once */
    if (parentList.size > 0) {
      selectedParent = parentList(0)
    } else {
      selectedParent = getNewOSStoreEntity()
    }
    selParentModel.setObject(selectedParent)

    //osCalendar.selParModel = VarModel(selectedParent)
  }

  /**
   * Open the model dialog to create a new schedule
   */

  val addScheduleOnClick = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} OSSchedule create a new schedule process started")
      /* To open a model dialog */
      try {
        mainScreen.removeMsg(target)
        if (selGroup.isValidRangeDef()) {
          var selParCopy = UFMUtils.deepCopy(selParentModel.getObject());
          val editModel = VarModel(selParCopy)
          val modalpanel = new OSAddSchedulePanel(editModel, modal.getContentId, OSSchedulePanel.this, mainScreen.MODE_NEW, modal)
          modal.setContent(modalpanel)
          modal.setInitialWidth(750)
          modal.setInitialHeight(430)
          modal.setTitle(mainScreen.getKeyVal("createNewScheduleTitle")) //editScheduleTitle
          /* To set the focus component */
          target.focusComponent(modalpanel.cbStoreGroup)

          /* To avoid the Warning "Do you want to navigate away from this page */
          target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
          modal.show(target)
        } else {
          mainScreen.showInfo("osDefOperationNotPossible", target)
        }
      } catch {
        case e: Throwable => log.error("" ,e)
      }
      log.info(s"${RootAppConstants.TRANS_END} OSSchedule create a new schedule process Ended")
    }
  val addSchedule = MSAjaxLink("AddStoreSchedule", addScheduleOnClick, storeWmc)(MSCompSettings(() => true, () => canEnable))
  storeWmc.add(addSchedule)

  /**
   * Open the model dialog to edit a schedule
   */
//  var deleteSchedule = new MSAjaxLink("DeleteStoreSchedule") {
//    private val serialVersionUID: Long = 1L
//    def onClick(target: AjaxRequestTarget) = {
//      /* To open a model dialog, for edit operation. */
//      try {
//        log.debug("Do delete store schedule operation")
//        mainScreen.removeMsg(target)
//        if (selGroup.isValidRangeDef()) {
//          var selDefOption = selGroup.getSelectedDef()
//          if (selDefOption != None) {
//            val orgDef = selDefOption.get
//            var orgDefCopy = orgDef.copy()
//            orgDefCopy.osStores_=(orgDef.osStores.filter(_.isSelected))
//            if (orgDefCopy.osStores.length > 0) {
//              val sbMsg = osGlue.doCreateNewOSDefForScheduleCUD(orgDefCopy, getLoggedInUserID, null, "D")
//              if (sbMsg.length() == 0) {
//                mainScreen.showInfo(osgdScheduleDeleteSuccess, target)
//                if(!DateUtil.isFutureDate(orgDef.validFrom)){
//                  //QC 19177 The validation messages are not shown after create/update/delete
//	              var lbDefs = selGroup._lbDefs
//	              lbDefs.update(lbDefs.indexOf(orgDef), orgDefCopy)
//	              selGroup.selectedDefID_=(orgDefCopy._id)
//	              mainScreen.headerPanel.modelEnty = mainScreen.reloadData(orgDefCopy, target)
//	              target.add(mainScreen.headerPanel.wmc)
//                }
//                doRefresh(target)
////                mainScreen.mainPage.pageParameters.set("paramDefValidFrom", RootApp.dateFormat.format(DateUtil.getNextDayDate()))
////                mainScreen.mainPage.pageParameters.set("isFromfilter", "true")
////                mainScreen.mainPage.pageParameters.set("paramDefId", orgDef._id.get)
////                setResponsePage(classOf[OSDetailsScreen], mainScreen.mainPage.pageParameters)
//              	} else if(sbMsg.toString().contains("MDERR:")) {
//              	  doRefresh(target)
//              	  mainScreen.showErrorMsg(mainScreen.getKeyVal("OSArticlesMissingValidity") + ": "+sbMsg.toString().substring(6), target)
//              } else {
//                doRefresh(target)
//                mainScreen.showError("osExportFiled", target)
//                mainScreen.showErrorMsg(sbMsg.toString, target)
//              }
//            } //end selection check.
//          } //end of existence check.
//        } else {
//          mainScreen.showInfo("osDefOperationNotPossible", target)
//        }
//      } catch {
//        case e: Throwable => {
//          log.error("deleteSchedule failed:" ,e)
//          mainScreen.showError("osgdScheduleDeleteFailed", target)
//        }
//      }
//    } //end of onClick
//    def onError(target: AjaxRequestTarget) = {}
//
//    override def onConfigure() = {
//      super.onConfigure
//      setEnabled(canEnable)
//    }
//
//    /* To get the confirmation dialog before delete the record */
//    override def getAjaxCallDecorator(): IAjaxCallDecorator = {
//      //        BEGIN QC24303 
//      /*        
//      new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
//      override 
//      */
//      new BlockUIDecorator(true ) {
//      //        END QC24303    
//        def preDecorateScript(script: CharSequence): CharSequence = {
//          "if(!confirm('" + conMsg + "')) return false;" + script
//        }
//      };
//    } //end of getAjaxCallDecorator
//  };

  val deleteScheduleOnclick = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN}  OSSchedule delete store schedule operation process started")
      /* To open a model dialog, for edit operation. */
      try {
        log.debug("Do delete store schedule operation")
        mainScreen.removeMsg(target)
        if (selGroup.isValidRangeDef()) {
          var selDefOption = selGroup.getSelectedDef()
          if (selDefOption != None) {
            val orgDef = selDefOption.get
            var orgDefCopy = orgDef.copy()
            orgDefCopy.osStores_=(orgDef.osStores.filter(_.isSelected))
            if (orgDefCopy.osStores.length > 0) {
              val sbMsg = osGlue.doCreateNewOSDefForScheduleCUD(orgDefCopy, getLoggedInUserID, null, "D")
              if (sbMsg.length() == 0) {
                mainScreen.showInfo(osgdScheduleDeleteSuccess, target)
                if(!DateUtil.isFutureDate(orgDef.validFrom)){
                  //QC 19177 The validation messages are not shown after create/update/delete
	              var lbDefs = selGroup._lbDefs
	              lbDefs.update(lbDefs.indexOf(orgDef), orgDefCopy)
	              selGroup.selectedDefID_=(orgDefCopy._id)
	              mainScreen.headerPanel.modelEnty = mainScreen.reloadData(orgDefCopy, target)
	              target.add(mainScreen.headerPanel.wmc)
                }
                doRefresh(target)
//                mainScreen.mainPage.pageParameters.set("paramDefValidFrom", RootApp.dateFormat.format(DateUtil.getNextDayDate()))
//                mainScreen.mainPage.pageParameters.set("isFromfilter", "true")
//                mainScreen.mainPage.pageParameters.set("paramDefId", orgDef._id.get)
//                setResponsePage(classOf[OSDetailsScreen], mainScreen.mainPage.pageParameters)
              	} else if(sbMsg.toString().contains("MDERR:")) {
              	  doRefresh(target)
              	  mainScreen.showErrorMsg(mainScreen.getKeyVal("OSArticlesMissingValidity") + ": "+sbMsg.toString().substring(6), target)
              } else {
                doRefresh(target)
                mainScreen.showError("osExportFiled", target)
                mainScreen.showErrorMsg(sbMsg.toString, target)
              }
            } //end selection check.
          } //end of existence check.
        } else {
          mainScreen.showInfo("osDefOperationNotPossible", target)
        }
      } catch {
        case e: Throwable => {
          log.error("deleteSchedule failed:" ,e)
          mainScreen.showError("osgdScheduleDeleteFailed", target)
        }
      }
      log.info(s"${RootAppConstants.TRANS_END} OSSchedule delete store schedule process process Ended")
    } //end of deleteScheduleOnclick
  val deleteSchedule = MSAjaxLink("DeleteStoreSchedule", deleteScheduleOnclick, storeWmc)(
      MSAjaxSettings(ConfirmationListener(mainScreen, "deleteConfirmation"),MSCompSettings(() => true, () => canEnable)))

  storeWmc.add(deleteSchedule)

  /**
   * To do the DB insert for OSStoreEntities
   */
  def doInsertSchedule(target: AjaxRequestTarget, lbOSStoreEnty: ListBuffer[OSStoreEntity]): Boolean = {
    var result = false
    try {
      if (lbOSStoreEnty.size > 0) {
        /* Set the change type to ADD*/
        lbOSStoreEnty.foreach(osStEnty => {
          osStEnty.resetChangeType; osStEnty.setChangeType(StateChangeType.ADD);
        })
        var osgDefEntityOption = selGroup.getSelectedDef()
        if (osgDefEntityOption != None) {
          val osgDefEnty = osgDefEntityOption.get
          var osgDefEntyCopy = UFMUtils.deepCopy(osgDefEnty)
          osgDefEntyCopy.osStores.clear()
          osgDefEntyCopy.osStores_=(lbOSStoreEnty)
          log.debug("osgDefEntyCopy:" + osgDefEntyCopy)
          log.debug("osgDefEntyCopy li of stores:" + osgDefEntyCopy.osStores)
          val sbMsg = osGlue.doCreateNewOSDefForScheduleCUD(osgDefEntyCopy, getLoggedInUserID, null, "C")
          if (sbMsg.length() == 0) {
            mainScreen.doRefresh(target)
            mainScreen.showInfo("osgdScheduleInsertSuccess", target)
            result = true
          //QC 19177 The validation messages are not shown after create/update/delete
          if (!DateUtil.isFutureDate(osgDefEnty.validFrom)) {
              var lbDefs = selGroup._lbDefs
              lbDefs.update(lbDefs.indexOf(osgDefEntityOption.get), osgDefEntyCopy)
              selGroup.selectedDefID_=(osgDefEntyCopy._id)
              mainScreen.headerPanel.modelEnty = mainScreen.reloadData(osgDefEntyCopy, target)
              target.add(mainScreen.headerPanel.wmc)
              //            mainScreen.mainPage.pageParameters.set("paramDefValidFrom", RootApp.dateFormat.format(DateUtil.getNextDayDate()))
              //            mainScreen.mainPage.pageParameters.set("isFromfilter", "true")
              //            mainScreen.mainPage.pageParameters.set("paramDefId", osgDefEntyCopy._id.get)
              //            setResponsePage(classOf[OSDetailsScreen], mainScreen.mainPage.pageParameters)
          }
          } else if (sbMsg.toString().contains("MDERR:")) {
            mainScreen.showErrorMsg(mainScreen.getKeyVal("OSArticlesMissingValidity") + ": "+sbMsg.toString().substring(6), target)
            result = false
          } else {
            mainScreen.showError("osExportFiled", target)
            mainScreen.showErrorMsg(sbMsg.toString(), target)
            result = false
          }
        } //end of def existence check.
      }
    } catch {
      case e: Exception => {
        mainScreen.showErrorMsg(mainScreen.getKeyVal("osgdScheduleInsertFailed") + ":" + e.getMessage(), target)
        log.error("" ,e)
      }
    }

    result
  } //end of doInsertSchedule

  /* Utility methods in main screen */
  def getStoreMD = mainScreen.storeMD
  def getOSStoreGroup = mainScreen.osStoreGroups
  def getLoggedInUserID = mainScreen.getLoggedInUserID()
  def getOSMaintenanceGroupGlue = mainScreen.osmGroupGlue

  /**
   * To load the initial data, base don the selected os group and os definition.
   */
  def loadInitialData(): Unit = {
    if (selGroup != null) {
      /* Clear the parent list if any */
      parentList.clear()

      var defsLi = selGroup.lbDefs
      if (defsLi != null && defsLi.size > 0) {

        /* Set the glue (which is having filter) to the OSGroupDefEntity */
        defsLi.foreach(osDef => osDef.osGlue_=(osGlue))

        if (selGroup.selectedDefID == None || selGroup.selectedDefID.get == -1) {
          parentList.appendAll(defsLi(0).osStores.sortWith((a, b) => (a.bkz.getOrElse(0) < b.bkz.getOrElse(0))))
          selectedParent = parentList.head
        } else {
          val selDefLi = defsLi.filter(_._id.get == selGroup.selectedDefID.get)
          if (selDefLi != null && selDefLi.size > 0) {
            parentList.appendAll(selDefLi(0).osStores.sortWith((a, b) => (a.bkz.getOrElse(0) < b.bkz.getOrElse(0))))
            if (parentList.isEmpty)
              selectedParent = getNewOSStoreEntity
            else
              selectedParent = parentList.head
          }
        }
      }
    } //end of null check.
  } //end of loadInitialData

  /**
   * To get the required store list, which will be shown in combo for adding a new store
   */
  def getCanAddedStLit = {
    var stores = (getStoreMD.values.map(_.stNr).toList.diff(parentList.map(_.bkz.getOrElse(0)).toList)).map(ele => ele + "").to[ListBuffer]
    mainScreen.closedStores.foreach(ele => {
      stores.-=(ele.toString())
    })

    stores.toList
  }
  
  /* To get the already existing store list */
  def getExistingStores = parentList.map(_.bkz.getOrElse(0)).toList

  def getNewOSStoreEntity(): OSStoreEntity = {
    var st = OSStoreEntity(false, -1, None, None, "", None)
    st.bestelltag_Mo_=(false); st.bestelltag_Di_=(false); st.bestelltag_Mi_=(false); st.bestelltag_Do_=(false)
    st.bestelltag_Fr_=(false); st.bestelltag_Sa_=(false); st.bestelltag_So_=(false);
    st.zweitelief_Mo_=(false); st.zweitelief_Di_=(false); st.zweitelief_Mi_=(false); st.zweitelief_Do_=(false)
    st.zweitelief_Fr_=(false); st.zweitelief_Sa_=(false); st.zweitelief_So_=(false);

    st.lieferzeit1_Mo_=(None); st.lieferzeit1_Di_=(None); st.lieferzeit1_Mi_=(None); st.lieferzeit1_Do_=(None); st.lieferzeit1_Fr_=(None);
    st.lieferzeit1_Sa_=(None); st.lieferzeit1_So_=(None);
    st.lieferzeit2_Mo_=(None); st.lieferzeit2_Di_=(None); st.lieferzeit2_Mi_=(None); st.lieferzeit2_Do_=(None); st.lieferzeit2_Fr_=(None);
    st.lieferzeit2_Sa_=(None); st.lieferzeit2_So_=(None);

    st
  } //end of getNewOSStoreEntity

  def getMainPage: OSDetailsScreen = mainScreen;
} //end of OSSchedulePanel