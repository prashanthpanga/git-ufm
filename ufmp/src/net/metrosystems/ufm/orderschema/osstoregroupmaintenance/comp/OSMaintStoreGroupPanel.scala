package net.metrosystems.ufm.orderschema.osstoregroupmaintenance.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap }
import org.apache.wicket.ajax.{ AjaxEventBehavior, AjaxRequestTarget}
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import net.metrosystems.base.web.component.{ MSModalWindow, MSPagingNavigatorWithSizeControl }
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.{ MSAjaxLink, MSIndicatingAjaxLink }
import net.metrosystems.base.web.component.util.{ MSCompSettings, MSCompVisibility }
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.orderschema.entity.{ OSGroupDefEntity, OSStoreEntity }
import net.metrosystems.ufm.orderschema.osstoregroupmaintenance.OSStoreScreenMaintenance
import net.metrosystems.ufm.orderschema.osstoregroupmaintenance.entity.OSMaintenanceGroupGlue
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.orderschema.osstoregroupmaintenance.entity.OSMaintenanceGroupGlue

/* Master Panel: OSMaintStoreGroupPanel
 * Detail Panel: OSMaintStoreGroupSelectionPanel */

object OSMaintStoreGroupPanel {
  def apply(id: String, masterList: VarModel[List[OSGroupDefEntity]] /*,loggedInUserId: String*/ , isAdmin: Boolean, mainPage: OSStoreScreenMaintenance) = { new OSMaintStoreGroupPanel(id, masterList /*,loggedInUserId*/ , isAdmin, mainPage) }
}

class OSMaintStoreGroupPanel(id: String, var masterList: VarModel[List[OSGroupDefEntity]], isAdmin: Boolean, mainPage: OSStoreScreenMaintenance)
  extends Panel(id) {

  this.setOutputMarkupId(true)

  var selectedRow: OSGroupDefEntity = null
  //  var newGDE: OSGroupDefEntity = null

  val osmgGlue = new OSMaintenanceGroupGlue("")
  
  var pageSize = 10
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1
  var currGroupPage = 1

  /* setMasterList Value */
  var _masterList: ListBuffer[OSGroupDefEntity] = new ListBuffer()
  val toBeDeleted: ListBuffer[OSGroupDefEntity] = new ListBuffer

  /* Sort the master list articles in ascending order */
  _masterList.++=:(masterList.getObject.sortWith((a, b) => (a.groupID.get < b.groupID.get)))

  /**
   * For any initialization operations.
   */
  def doInitialize = {
    try {
      if (_masterList.size > 0) {
        mainPage.osMaintStoreGroupSelectionPanel.updateLDVList(_masterList.head.grpStores.sortWith((a, b) => (a.bkz.asInstanceOf[Option[Int]].get < b.bkz.asInstanceOf[Option[Int]].get)), getSts4Disable(Some(_masterList.head)))
        selectedRow = _masterList.head
      } //end of size check.
    } catch {
      case e: Exception => log.error(" OSMGroup list initialization failed:" ,e)
    }
  } //end of doInitialize	  

  /* set first Row selected */
  doInitialize

  val osMaintGroupPanelForm = new Form("osMaintGroupPanelForm")
  this add (osMaintGroupPanelForm)
  osMaintGroupPanelForm.setOutputMarkupId(true)

  // Modal Dialog for new Maintenance Group
  val modal: MSModalWindow = new MSModalWindow("modal")
  osMaintGroupPanelForm add modal

  val mainwmc = new WebMarkupContainer("maingroupwmc")
  mainwmc.setOutputMarkupId(true)
  osMaintGroupPanelForm.add(mainwmc)

  // create Header Information
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("grpIDLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("grpNameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("grpCommentLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("grpTypeLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("EditButtonLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("GroupDelButtonLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        masterList.setObject(Nil); masterList.setObject(masterList.getObject ++ (_masterList.toList));
        _masterList.clear();

        /* Sorting */
        var sortingAlg = this.getId() match {
          case ("grpIDLnk") if ascendingSort => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => if (a1.groupID.get < a2.groupID.get) true else false
          case ("grpIDLnk") => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => if (a1.groupID.get > a2.groupID.get) true else false
          case ("grpNameLnk") if ascendingSort => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => if (a1.groupName < a2.groupName) true else false
          case ("grpNameLnk") => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => if (a1.groupName > a2.groupName) true else false
          case ("grpCommentLnk") if ascendingSort => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => if (a1.comment == null) true else if (a2.comment == null) false else if (a1.comment < a2.comment) true else false
          case ("grpCommentLnk") => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => if (a1.comment == null) false else if (a2.comment == null) true else if (a1.comment > a2.comment) true else false
          case ("grpTypeLnk") if ascendingSort => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => if (a1.groupType == null) true else if (a2.groupType == null) false else if (a1.groupType < a2.groupType) true else false
          case ("grpTypeLnk") => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => if (a1.groupType == null) false else if (a2.groupType == null) true else if (a1.groupType > a2.groupType) true else false
          case _ => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.getObject.sortWith(sortingAlg))

        /* tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")

      } //end of onClick
    } //end of MSIndicatingAjaxLink

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /* creation possible Range of results (Pager for switching in Groups) */
  var ldv = new ListDataProvider[OSGroupDefEntity](_masterList)

  /* creation of Master - DataView */
  var osGroupListDataView = new DataView[OSGroupDefEntity]("osGroupList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[OSGroupDefEntity]) {

      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage.toInt

      /* for the Pager */
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage
      } //end of page size change check.

      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedRow)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      wmc.setOutputMarkupId(true)
      item add wmc

      /* To Get Master Detail */
      val osGroupEntity = item.getModelObject()

      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          setSelectedParentObject(osGroupEntity)
          /*if(osGroupEntity.getChangeType.equals(StateChangeType.UPDATE)
              ||osGroupEntity.getChangeType.equals(StateChangeType.DELETE)||osGroupEntity.getChangeType.equals(StateChangeType.ADD))
            mainPage.buttonPanel.enableStatus = true
          else 
          mainPage.buttonPanel.enableStatus = false
          target add mainPage.buttonPanel*/

          /* show related Store Information to this OSMGroup */
          populateChildRecords(target, osGroupEntity.grpStores, getSts4Disable(Some(osGroupEntity)))
        }
      })

      wmc add new MSLabel("grpID", VarModel(osGroupEntity.groupID.getOrElse(""))).setVisible(linkMap.get("grpIDLnk").get.isVisible)
      wmc add new MSLabel("grpName", VarModel(osGroupEntity.groupName)).setVisible(linkMap.get("grpNameLnk").get.isVisible)
      wmc add new MSLabel("grpComment", VarModel(osGroupEntity.comment)).setVisible(linkMap.get("grpCommentLnk").get.isVisible)
      wmc add new MSLabel("grpType", VarModel(osGroupEntity.groupType)).setVisible(linkMap.get("grpTypeLnk").get.isVisible)

      /* Delete Update Function */
      wmc add (renderGroupDelImage("OSMGroupDelButton", osGroupEntity,
        MSCompSettings(() => { !(osGroupEntity.grpStores.filter(_._isSelected == true).size > 0) })))
      wmc add (renderGroupEditImage("OSMEditButton", osGroupEntity,
        MSCompSettings({ linkMap.get("grpIDLnk").get.isVisible })))

    } //end of populateItem

  } //end of art list DataView object
    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  osGroupListDataView.setItemsPerPage(pageSize)
  osGroupListDataView
  //end of createDataView  
  mainwmc.add(osGroupListDataView)

  /* To handle the page navigation for the table */
  var groupPager = new MSPagingNavigatorWithSizeControl("GROUPPAGER", osGroupListDataView, null, true, null, null, null,this.getClass.getSimpleName)
  mainwmc.add(groupPager)

  // the second parameter ensures that onClick on the table row the input field is selected
  // if that click is on the callStorePanelLnk, a flag is set for this event, then the focus is set via this select, and in the onFocus 
  // the event for clicking on the link is handled
  //#W6S
//  mainwmc.add(new TableClickSelectionBehavior("#pageList", "", "$(this).find('input.inputdefault').select();"))
  mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  //#W6E
  mainwmc.add(new TableHighlightBehavior("#pageList"))

  /**
   * To populate the list of child records (OSMGStoreDef) based on the selected OSMGroup
   */
  def populateChildRecords(target: AjaxRequestTarget, _childRecords: ListBuffer[OSStoreEntity], islandStores:ListBuffer[Int]) = {
    mainPage.osMaintStoreGroupSelectionPanel.updateLDVList(ListBuffer() ++ _childRecords.sortWith((a, b) => (a.bkz.asInstanceOf[Option[Int]].get < b.bkz.asInstanceOf[Option[Int]].get)), islandStores)
    mainPage.osMaintStoreGroupSelectionPanel.mainwmc addOrReplace mainPage.osMaintStoreGroupSelectionPanel.createDataView
    target.add(mainPage.osMaintStoreGroupSelectionPanel.mainwmc)
  } //end of populateChildRecords    

  /**
   * To set the selected master value object to the global object.
   */
  def setSelectedParentObject(selVO: OSGroupDefEntity): Unit = selectedRow = selVO

  /**
   * To set the selection data, to capture the  selected article, current art index and current art index on page
   */
  def setSelectionData(item: Item[OSGroupDefEntity]) = {
    selectedRow = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _masterList.indexOf(selectedRow)
  }

  var addNewGroup: Boolean = false
  /**
   * Open the model dialog to create a new OSMGroup
   */
  var addOSMGroup = MSAjaxLink("AddPAUAR", 
    (target: AjaxRequestTarget) => {
      /* To open a model dialog */

      try {
        mainPage.removeMsg(target)

        var storesList = mainPage.osMainGroupGlue.loadGrpStores(0)
        populateChildRecords(target, storesList, getSts4Disable(None))

        selectedRow = OSGroupDefEntity(None, None, "", "",false, null, null, storesList)
        selectedRow.setChangeType(StateChangeType.ADD)

        val modalpanel = new CreateOSMaintenanceGroupPanel(modal.getContentId, modal, OSMaintStoreGroupPanel.this)
        addNewGroup = true
        modal.setContent(modalpanel)
        modal.setTitle(mainPage.getKeyVal("createNewOSMaintGroupTitle"))

        target.focusComponent(modalpanel.grpName)

        /* To avoid the Warning "Do you want to navigate away from this page */
        target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
        modal.show(target)
      } catch {
        case e: Throwable => log.error("" ,e)
      }
    }, mainwmc)

  mainwmc.add(addOSMGroup)
  mainwmc.add(new TableClickSelectionBehavior("#puartable"))
  mainwmc.add(new TableHighlightBehavior("#puartable"))

  /**
   * Callback form modal dialog
   */
  def CreateOSMGroupDef(target: AjaxRequestTarget): Boolean = {
    var isCreated = true
    try {
      addNewGroup = false
      _masterList.+=(selectedRow)
      if(selectedRow.getChangeType.equals(StateChangeType.UPDATE)
              ||selectedRow.getChangeType.equals(StateChangeType.DELETE)||selectedRow.getChangeType.equals(StateChangeType.ADD))
      mainPage.buttonPanel.setBtnEnabled(true, target)
    } catch {
      case e: Exception => {
        log.error("create New Group failed, reason:" ,e)
        var userMsg = getUserMessage(e)
        if (userMsg.trim().equals("")) {
          //mainPage.showErrorMsg(mainPage.getKeyVal("newGroupSaveFailed") + ":" + e.getMessage(), target)
          mainPage.showErrorMsg("newGroupSaveFailed" + ":" + e.getMessage(), target)
        } else {
          mainPage.showErrorMsg(mainPage.getKeyVal("newGroupSaveFailed") + ":" + userMsg, target)
        }
      }
    }
    isCreated
  } //end of CreateOSMGroupDef  

  /**
   * To render the delete button of OSMGroup records from the parent list.
   */
//#W6S  
//  def renderGroupDelImage(markupid: String, gde: OSGroupDefEntity, sett: MSCompSettings): MSAjaxLink[Nothing] = {
//    val ajButton = new MSAjaxLink(markupid) with MSCompVisibility {
//
//      var msSettings = sett
//
//      def onClick(target: AjaxRequestTarget): Unit = {
//        try {
//
//          selectedRow = gde
//          _masterList.-=(gde)
//          toBeDeleted.+=(gde)
//
//          gde.setChangeType(StateChangeType.DELETE)
//
//          if (_masterList.size > 0) {
//            /* Set the proper parent after deletion and populate the 
//	         * child records */
//            selectedRow = _masterList.head
//            populateChildRecords(target, selectedRow.grpStores)
//          } else {
//            populateChildRecords(target, new ListBuffer[OSStoreEntity]())
//          } //end of parentList elements check.
//
//          target.add(mainwmc) // has the problem that the confirmatin Dialog will cause a 
//          // focus lost  - that causes that the Tab is lateron not selected .... .
//        } finally {
//          mainPage.buttonPanel.setBtnEnabled(true, target)
//        }
//        mainPage.buttonPanel.setBtnEnabled(true, target)
//      } //end of onClick
//
//      def onError(target: AjaxRequestTarget) = {}
//
//      /* To get the confirmation dialog before delete the record */
//      //#W6S
////      override def getAjaxCallDecorator(): IAjaxCallDecorator = {
////        new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
////          override def preDecorateScript(script: CharSequence): CharSequence = {
////            var conMsg = mainPage.getKeyVal("deleteConfirmation")
////            "if(!confirm('" + conMsg + "')) return false;" + script
////          }
////        };
////      } //end of getAjaxCallDecorator  """document.getElementByID("mainwmc'").focus(); """ 
//    };
//    ajButton add ConfirmationBehavior(mainPage, "deleteConfirmation")
//    /* Only for admin user it will be enabled */
//    ajButton setEnabled isAdmin
//    ajButton
//  } //end renderGroupDelImage
  def renderGroupDelImage(markupid: String, gde: OSGroupDefEntity, sett: MSCompSettings): MSAjaxLink[_] = {
    val ajButtonOnClick = (target: AjaxRequestTarget) => {
        try {

          selectedRow = gde
          _masterList.-=(gde)
          toBeDeleted.+=(gde)

          gde.setChangeType(StateChangeType.DELETE)

          if (_masterList.size > 0) {
            /* Set the proper parent after deletion and populate the 
	         * child records */
            selectedRow = _masterList.head
            populateChildRecords(target, selectedRow.grpStores, getSts4Disable(Some(selectedRow)))
          } else {
            populateChildRecords(target, new ListBuffer[OSStoreEntity](), getSts4Disable(Some(selectedRow)))
          } //end of parentList elements check.

          target.add(mainwmc) // has the problem that the confirmatin Dialog will cause a 
          // focus lost  - that causes that the Tab is lateron not selected .... .
        } finally {
          mainPage.buttonPanel.setBtnEnabled(true, target)
            }   
        mainPage.buttonPanel.setBtnEnabled(true, target)
        }
    val ajButton = MSAjaxLink(markupid, ajButtonOnClick)(
        MSAjaxSettings(ConfirmationListener(mainPage, "deleteConfirmation"),MSCompSettings(sett.visibility, () => isAdmin)))
//    ajButton.ajaxSettings.aclList.+:(ConfirmationBehavior(mainPage, "deleteConfirmation"))
    /* Only for admin user it will be enabled */
    ajButton setEnabled isAdmin
    ajButton
  } //end renderGroupDelImage
//#W6E  
  /* Flag to identify the if Group will be added change */

  /**
   * To render the delete button of Group record and if user clicks on it
   * it will delete the given Group from the parent list.
   */
//#W6S  
//  def renderGroupEditImage(markupid: String, gde: OSGroupDefEntity, sett: MSCompSettings): MSAjaxLink[Nothing] = {
//    val ajButton = new MSAjaxLink(markupid) with MSCompVisibility {
//      private val serialVersionUID: Long = 1L
//
//      var msSettings = sett
//
//      def onClick(target: AjaxRequestTarget) = {
//
//        /* We are edit a record */
//        addNewGroup = false
//        OSMaintStoreGroupPanel.this.selectedRow = gde
//        try {
//          mainPage.removeMsg(target)
//          val modalpanel = new CreateOSMaintenanceGroupPanel(modal.getContentId, modal, OSMaintStoreGroupPanel.this)
//          modal.setContent(modalpanel)
//          modal.setTitle(mainPage.getKeyVal("createNewOSMaintGroupTitle"))
//
//          /* To set the focus component */
//          target.focusComponent(modalpanel.grpName)
//
//          /* To avoid the Warning "Do you want to navigate away from this page */
//          target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
//          modal.show(target)
//
//        } catch {
//          case e: Throwable => log.error("" ,e)
//        }
//      } //end of onClick
//
//      def onError(target: AjaxRequestTarget) = {}
//
//      /* To get the confirmation dialog before delete the record */
//      //#W6S
////      override def getAjaxCallDecorator(): IAjaxCallDecorator = {
////        new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
////          override def preDecorateScript(script: CharSequence): CharSequence = {
////            var conMsg = mainPage.getKeyVal("updateConfirmation")
////            "if(!confirm('" + conMsg + "')) return false;" + script
////          }
////        };
////      } //end of getAjaxCallDecorator  """document.getElementByID("mainwmc'").focus(); """ 
//    };
//    ajButton add ConfirmationBehavior(mainPage,"updateConfirmation")
//    /* Only for admin user it will be enabled */
//    ajButton setEnabled isAdmin
//    ajButton
//  } //end renderGroupEditImage
  def renderGroupEditImage(markupid: String, gde: OSGroupDefEntity, sett: MSCompSettings): MSAjaxLink[_] = {
    val ajButtonOnClick = (target: AjaxRequestTarget) => {

        /* We are edit a record */
        addNewGroup = false
        OSMaintStoreGroupPanel.this.selectedRow = gde
        try {
          mainPage.removeMsg(target)
          val modalpanel = new CreateOSMaintenanceGroupPanel(modal.getContentId, modal, OSMaintStoreGroupPanel.this)
          modal.setContent(modalpanel)
          modal.setTitle(mainPage.getKeyVal("createNewOSMaintGroupTitle"))

          /* To set the focus component */
          target.focusComponent(modalpanel.grpName)

          /* To avoid the Warning "Do you want to navigate away from this page */
          target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
          modal.show(target)

        } catch {
          case e: Throwable => log.error("" ,e)
        }
          }
    val ajButton = MSAjaxLink(markupid, ajButtonOnClick)(
        MSAjaxSettings(ConfirmationListener(mainPage, "updateConfirmation"),MSCompSettings(() => true, () => isAdmin)))
//    ajButton.ajaxSettings.aclList.+:(ConfirmationBehavior(mainPage, "updateConfirmation"))
    /* Only for admin user it will be enabled */
    ajButton setEnabled isAdmin
    ajButton
  } //end renderGroupEditImage
//#W6E

  /**
   * To set the delete state change type for both OSGroupDefEntity
   * and OSMaintenanceGroupStoreEntity objects
   */

  /**
   * Method to respond for button panel save.
   */
  def onSaveClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in OSMGroup class")
    try {
      /* synchronize Values with DB */
      if (mainPage.osMainGroupGlue.doSync(_masterList.++=(toBeDeleted))) {
        resetGroup(target)
       // mainPage.showInfo(mainPage.getKeyVal("saveOSMGroupParamsSuccess"), target)
        mainPage.showInfo("saveOSMGroupParamsSuccess", target)
        mainPage.btnPanel.setBtnEnabled(false, target)
        toBeDeleted.clear()
      } else //mainPage.showError(mainPage.getKeyVal("saveOSMGroupParamsFailed"), target)
      mainPage.showErrorMsg("saveOSMGroupParamsFailed", target)
    } catch {
      case e: Exception => {
        log.error("Save Group params failed, reason:" ,e)
        var userMsg = getUserMessage(e)
        if (userMsg.trim().equals("")) {
          //mainPage.showError(mainPage.getKeyVal("saveOSMGroupParamsFailed") + ":" + e.getMessage(), target)
          mainPage.showErrorMsg("saveOSMGroupParamsFailed" , target)
        } else {
          //mainPage.showError(mainPage.getKeyVal("saveOSMGroupParamsFailed") + ":" + userMsg, target)
          mainPage.showErrorMsg("saveOSMGroupParamsFailed" + ": " + userMsg, target)
        }
      }
    }
  } //end of save click  

  /**
   * To get the exception related user message.
   */
  def getUserMessage(e: Exception): String = {
    var usrMsg = ""
    var expMsg = e.toString()
    if (expMsg.contains("HAW_UK")) {
      usrMsg = mainPage.getKeyVal("newGroupSaveFailed")
    }else if (expMsg.contains("ORA-01400"))
       usrMsg = "Selected store is closed"
    usrMsg
  } //end of matchName

  /**
   * Method to respond for button panel cancel.
   */
  def onCancelClick(target: AjaxRequestTarget) {
    resetGroup(target, false)
  } //end of cancel click.

  /**
   * to get List of EntityData
   */
  def getEntityData(): Unit = {
    try {

      /* Clear the existing list, and load*/
      _masterList.clear()
      val liParent = mainPage.osMainGroupGlue.loadAllOSMGroups //(null)
      var liExists: ListBuffer[Int] = new ListBuffer()
      liParent.foreach(ele => liExists.append(ele.groupID.get))

      /* Append the newly fetched record list */
      _masterList.appendAll(liParent.sortWith((a, b) => a.groupID.get < b.groupID.get))
      mainPage.osMainGroupList.setObject(_masterList.toList);
    } catch {
      case e: Throwable => log.error("Getting entity data of OSM Group - OSM Group Store is failed:" ,e)
    }
  } //end of getEntityData	

  /**
   * To reset the Group with DB values, like refresh
   */
  def resetGroup(target: AjaxRequestTarget, isForSave: Boolean = true): Unit = {
    try {
      /* Based on existing current page, header records will be shown to the user */
      val selGroupPage = (groupPager.getPageable().getCurrentPage() + 1)
      var selParentNo = 0
      if (pageSize >= _masterList.size) {
        selParentNo = groupPager.getPageable().getCurrentPage().intValue()
      } else {
        selParentNo = ((selGroupPage * pageSize) - pageSize).intValue
      }
      if (selParentNo < 0) selParentNo = 0

      /* Reload the values from the data base, and refresh the target
	   * by giving the main container */
      getEntityData
      
      /* To show the first parent record of that page, and its Childs as selected onces.*/
      if (_masterList.size > 0) {
        setSelectedParentObject(_masterList.head)
        mainPage.osMainGroupStoreList.clear()
        mainPage.osMainGroupStoreList.appendAll(selectedRow.grpStores)
        mainPage.osMaintStoreGroupSelectionPanel.updateLDVList(selectedRow.grpStores.sortWith((a, b) => (a.bkz.asInstanceOf[Option[Int]].get < b.bkz.asInstanceOf[Option[Int]].get)), getSts4Disable(Some(_masterList.head)))
      }

      if (!isForSave) {
        //mainPage.showInfo(mainPage.getKeyVal("reloadOSMGroupParamsSuccess"), target)
        mainPage.showInfo("reloadOSMGroupParamsSuccess", target)
        mainPage.btnPanel.setBtnEnabled(false, target)
      }

      target.add(mainPage.formOSMaintGroup)
    } catch {
      case e: Exception => {
        log.error("Re-sync OSMGroup params failed, reason:" ,e)
       // mainPage.showError(mainPage.getKeyVal("reloadOSMGroupParamsFailed") + ":" + e.getMessage(), target)
        mainPage.showError("reloadOSMGroupParamsFailed" + ":" + e.getMessage(), target)
      }
    } //end of try
  } //end of resetGroup  
  
  def getMainPage :OSStoreScreenMaintenance = mainPage

  /** 
   *  Check whether the newly created group is isLandGroup or not, 
   *  and enable/disable the stores accordingly 
   */
  def enableOrDisableStsForNewIsolandGroups(target: AjaxRequestTarget) = {
    /* Check whether the newly created group is isLandGroup or not,   
     * and enable/disable the stores accordingly */
    (!selectedRow.groupID.isDefined && selectedRow.isIslandGroup && selectedRow.grpStores.filter(_.isSelected).isEmpty) match {
      case true => {
        var storesList = getMainPage.osMainGroupGlue.loadGrpStores(0)
        populateChildRecords(target, storesList, getSts4Disable(Some(selectedRow)))
}

      case false => /* Do nothing */
    }
  }
  
  /**
   * To get the list of st for disable for MLAND store group 
   */
  def getInmemoryIslandStores(osgDefEnty: Option[OSGroupDefEntity]) = { 
    osgDefEnty.isDefined match {
      case true  => _masterList.filter(stg => (stg.isIslandGroup && !(stg.groupName.equalsIgnoreCase(osgDefEnty.get.groupName)))).map(_.grpStores.filter(_.isSelected)).flatten.map(_.hier_lfd.getOrElse(-1)).distinct
      case false => _masterList.filter(_.isIslandGroup).map(_.grpStores.filter(_.isSelected)).flatten.map(_.hier_lfd.getOrElse(-1)).distinct
    }
  }
  
  /**
   * To get the list of st for disable for ISLAND store group
   */
  def getInmemoryDisabledSts(osgDefEnty: Option[OSGroupDefEntity]) = {
    osgDefEnty.isDefined match {
      case true  => _masterList.filter(ele => ele.isIslandGroup && !(ele.groupName.equalsIgnoreCase(osgDefEnty.get.groupName))).map(_.grpStores.filter(_.isSelected)).flatten.map(_.hier_lfd.getOrElse(-1)).distinct
      case false => _masterList.map(_.grpStores.filter(_.isSelected)).flatten.map(_.hier_lfd.getOrElse(-1)).distinct
    }
  }
  
  /**
   * Get the stores to desable the selection. 
   */
  def getSts4Disable(osgDefEnty: Option[OSGroupDefEntity]):ListBuffer[Int] =  {
    val inListIslandSts = ListBuffer[Int]()
    (osgDefEnty.isDefined && osgDefEnty.get.isIslandGroup) match {
      case true  => {
        log.debug(" This is ILAND STG")
        //inListIslandSts.appendAll(mainPage.osMainGroupGlue.getDisabledSts(osgDefEnty.get.groupID)) //Fetching from DB
        inListIslandSts.appendAll(getInmemoryDisabledSts(osgDefEnty))
      }
      case false => {
        log.debug(" This is MLAND STG")
        //inListIslandSts.appendAll(mainPage.osMainGroupGlue.getIslandStores()) //Fetching from DB
        //inListIslandSts.appendAll(getInmemoryIslandStores(osgDefEnty))  //in demo of POSlit it is agreed to have island stores in MLand group.
      }
    }
    inListIslandSts
  }
}