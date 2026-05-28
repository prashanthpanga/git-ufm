package net.metrosystems.ufm.orderschema.osgroupmaintenance.comp

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{HashMap, ListBuffer, ListMap}
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.{AjaxEventBehavior, AjaxRequestTarget}
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import org.apache.wicket.model.{IModel, Model}
import net.metrosystems.base.util.{DateUtil, StateChangeType}
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.{TableClickSelectionBehavior, TableHighlightBehavior}
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.{MSAjaxLink, MSIndicatingAjaxSortLink}
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.orderschema.entity.{OSGlue, OSGroupDefEntity, OSGroupEntity}
import net.metrosystems.ufm.orderschema.osgroupmaintenance.{OSGroupScreen, OSGroupValidation}
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.RootAppConstants

class OSGroupPanel(id: String, loggedInUserId: String, mainPage: OSGroupScreen) extends Panel(id) {
  val _masterList: ListBuffer[OSGroupEntity] = new ListBuffer()
  val _chaildList: ListBuffer[OSGroupDefEntity] = new ListBuffer()
  val session = mainPage.session
  var tranEnd = ""
  
  mainPage.determinePageParam
  val osGlue = new OSGlue(Option(mainPage.getSelFilterEntity()))
  val ADD_MODE = "ADD"; val EDIT_MODE = "EDIT";
  var tempGroupLiBuf = new ListBuffer[OSGroupEntity]
  var tempDefLiBuf = new ListBuffer[OSGroupDefEntity]
  var newGroupName = ""
  var delMap = new HashMap[Int, ListBuffer[Int] with java.io.Serializable]()
  var showGroups = true
  var validation = new OSGroupValidation(mainPage)
  
  /* To get the status of selected date */
  mainPage.determinePageParam  
  var canEnable  = !mainPage.isCurrentDt
  log.debug("canEnable:" + canEnable)
  log.debug("=================================================")
  _masterList.appendAll(getEntityData.sortBy(_.name))
  if (_masterList.size > 0) { mainPage.setVisibilityStatus(false)         
  } else { mainPage.setVisibilityStatus(true) }

  /* Set the initial values if required, to any variables */
  doInitialize

  var selGroup: OSGroupEntity = _
  var selDef: OSGroupDefEntity = _
  var pageSize = 60

  val osGroupForm = new Form("osGroupForm")
  this add (osGroupForm)
  osGroupForm.setOutputMarkupId(true)

  /**
   * To initialize the child list, while loading the screen.
   */
  def doInitialize = {
    if (_masterList.size > 0) {            
      _masterList.foreach(_.osGlue_=(osGlue))
      _chaildList.appendAll(_masterList.head.lbDefs)
      //QC 17518 pass the filter date which is required for OS having valid from in past
      _chaildList.foreach(_.osGlue_=(osGlue))
      selGroup = _masterList.head
      session.capture.put(session.os_sel_group, selGroup)
      
      /* If def is null get the first def */
      if(selDef == null && selGroup.lbDefs.size > 0) selDef = selGroup.lbDefs.head      
      session.capture.put(session.os_sel_grp_def, selDef)
      
      _masterList.sortBy(_.name)
    }
  }

  /* Add the model window */
  val groupModal: MSModalWindow = new MSModalWindow("groupModal")
  osGroupForm add groupModal

  /* Add the model window */
  val defModal: MSModalWindow = new MSModalWindow("defModal")
  osGroupForm add defModal

  val groupWmc = new WebMarkupContainer("osGroupwmc")
  groupWmc.setOutputMarkupId(true)
  groupWmc.setOutputMarkupPlaceholderTag(true)
  osGroupForm.add(groupWmc)

  /* Create table header List */
  var osgLinkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  groupWmc add createGroupIndicatingAjaxLink("OSGIdLink", osgLinkMap, classOf[Int])
  groupWmc add createGroupIndicatingAjaxLink("OSGNameLink", osgLinkMap, classOf[Int])
  groupWmc add createGroupIndicatingAjaxLink("OSGEditLink", osgLinkMap, classOf[Int])
  groupWmc add createGroupIndicatingAjaxLink("OSGDelLink", osgLinkMap, classOf[Int])

  /* To handle ajax links click operation */
  def createGroupIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        tempGroupLiBuf.clear(); tempGroupLiBuf.appendAll(_masterList)
        _masterList.clear
        var sortingAlg = this.getId() match {
          case ("OSGIdLink") if ascendingSort => (a1: OSGroupEntity, a2: OSGroupEntity) => if (a1.disID < a2.disID) true else false   
          case ("OSGIdLink") => (a1: OSGroupEntity, a2: OSGroupEntity) => if (a1.disID > a2.disID) true else false 
          case ("OSGNameLink") if ascendingSort => (a1: OSGroupEntity, a2: OSGroupEntity) => a1.name < a2.name
          case ("OSGNameLink") => (a1: OSGroupEntity, a2: OSGroupEntity) => a1.name > a2.name
          case _ => (a1: OSGroupEntity, a2: OSGroupEntity) => true
        } //end of match	    

        ascendingSort = !ascendingSort
        _masterList.appendAll(tempGroupLiBuf.sortWith(sortingAlg))
        target.add(groupWmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Data provider and Data view for the table */
  var groupLdv = new ListDataProvider[OSGroupEntity](_masterList)
  var groupDataView = prepareGroupDataView(groupLdv)

  groupWmc.add(groupDataView)
  /* To handle the page navigation for the table */

  groupWmc.add(TableClickSelectionBehavior("#osgrouptable"))
  groupWmc.add(new TableHighlightBehavior("#osgrouptable"))

  var selectedItemNo = 0
  def getSelectedItemNo() = selectedItemNo
  
  def clickAction(target: AjaxRequestTarget, item: Item[OSGroupEntity]) {
    selectedItemNo = item.getIndex()
    selGroup = item.getModelObject
    populateChildRecords(target, selGroup.lbDefs)
    session.capture.put(session.os_sel_group, selGroup)
    /* If def is null get the first def */
    if (selDef == null && selGroup.lbDefs.size > 0) selDef = selGroup.lbDefs.head
    session.capture.put(session.os_sel_grp_def, selDef)
    if (target!= null) target.add(defWmc)
  }  

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareGroupDataView(ldv: ListDataProvider[OSGroupEntity]): DataView[OSGroupEntity] = {
    var groupDataView = new DataView[OSGroupEntity]("OSGTable", ldv) {
      val serialVersionUID = 1L
      add(new setTabFocusOnLoad())
      
      @Override
      def populateItem(item: Item[OSGroupEntity]) {
        //#W6S
        val wmc = new RowWMC("OSGRowWmc", item)
//        val wmc = new RowWMC("OSGRowWmc", item, clickAction, () => selectedItemNo)
        //#W6E
        val osgEntity = item.getModelObject()
        item add wmc

        /* To capture the selected row/object in the data view */
//#W6S        
//        item.add(new AjaxEventBehavior("onclick") {
//          def onEvent(target: AjaxRequestTarget) {
//            selGroup = item.getModelObject            
//            populateChildRecords(target, selGroup.lbDefs)
//            session.capture.put(session.os_sel_group, selGroup)
//            /* If def is null get the first def */
//            if(selDef == null && selGroup.lbDefs.size > 0) selDef = selGroup.lbDefs.head
//            session.capture.put(session.os_sel_grp_def, selDef)
//          }
//        })
        item.add(new AjaxEventBehavior("onclick") {
          override def updateAjaxAttributes(attributes: AjaxRequestAttributes) {
            super.updateAjaxAttributes(attributes)
            attributes.setAllowDefault(true)
          }
          def onEvent(target: AjaxRequestTarget) {
            clickAction(target, item)
          }
        })

        /* Wicket binding and column binding value object */
        var lblOSGId = getMSLabel("OSGId", VarModel(osgEntity.disID), osgEntity) //disID
        var lblOSGName = getMSLabel("OSGName", VarModel(osgEntity.name), osgEntity)
        wmc.add(lblOSGId.setVisible(osgLinkMap.get("OSGIdLink").get.isVisible))
        wmc.add(lblOSGName.setVisible(osgLinkMap.get("OSGNameLink").get.isVisible))

        wmc.add(renderOSGroupEditImage("OSGEdit", item))
        wmc.add(renderOSGroupDelImage("OSGDel", item))
      }
    } //end of DataView

//    groupDataView setItemsPerPage (pageSize)
      /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
if(userPreferedRows!=0)pageSize=userPreferedRows
    groupDataView.setItemsPerPage(pageSize.toLong)    
    groupDataView
  } //end of creating a DataView 

  /**
   * To populate the list of child records (CutOffTimes) based on the selected PurchaseArea
   */
  def populateChildRecords(target: AjaxRequestTarget, _childRecords: ListBuffer[OSGroupDefEntity]) = {
    _chaildList.clear()    
    _chaildList.appendAll(_childRecords)
    _chaildList.foreach(_.osGlue_=(osGlue))
    target.add(defWmc)
  } //end of populateChildRecords  

  /**
   * To add the new PAXD Supplier to the data view.
   */
//#W6S  
//  var openAddGroupDialog = new MSAjaxLink("AddOSGroup") {
//    private val serialVersionUID: Long = 1L
//    def onClick(target: AjaxRequestTarget) = {            
//      openGroupDialog(target, ADD_MODE)    
//    } //end of onClick
//
//    def onError(target: AjaxRequestTarget) = {}
//    
//    override def onConfigure() = { 
//      super.onConfigure
//      setEnabled(canEnable)
//    }    
//  };
  val openAddGroupDialogOnClick = (target: AjaxRequestTarget) => openGroupDialog(target, ADD_MODE)
  val openAddGroupDialog = MSAjaxLink("AddOSGroup", openAddGroupDialogOnClick, groupWmc)(MSCompSettings(() => true,() => canEnable))

//#W6E  
    
  def openGroupDialog(target: AjaxRequestTarget, mode: String): Unit = {
    /* To open a model dialog */
    try {
      mainPage.removeMsg(target)
      /* To show the selected puar in model dialog */
      if (mode.equalsIgnoreCase(EDIT_MODE)) newGroupName = selGroup.name else newGroupName = ""
      val addGroupPnl = new OSAddGroupPanel(groupModal.getContentId, groupModal, OSGroupPanel.this, mode)
      groupModal.setContent(addGroupPnl)
      groupModal.setInitialWidth(400)
      groupModal.setInitialHeight(200)      
      mode match {
        case ADD_MODE => groupModal.setTitle(mainPage.getKeyVal("osAddGroupTitle"))         
        case _ => groupModal.setTitle(mainPage.getKeyVal("osEditGroupTitle"))
      }
      /* To set the focus component */
      target.focusComponent(addGroupPnl.txtField)

      /* To avoid the Warning "Do you want to navigate away from this page */
      target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
      groupModal.show(target)
    } catch { case e: Throwable => log.error("",e) }
  }

  def openDefDialog(target: AjaxRequestTarget, OSGDefEntity: OSGroupDefEntity, mode: String): Unit = {
    try {
      mainPage.removeMsg(target)
      val addDefPnl = new OSAddDefPanel(defModal.getContentId, defModal, OSGDefEntity, OSGroupPanel.this, mode, mainPage.pageParameters)
      defModal.setContent(addDefPnl)
      defModal.setInitialWidth(450)
      defModal.setInitialHeight(350)            
      mode match {
        case ADD_MODE => defModal.setTitle(mainPage.getKeyVal("osAddGroupDefTitle"))         
        case _        => defModal.setTitle(mainPage.getKeyVal("osEditGroupDefTitle"))
      }      
      /* To set the focus component */
      target.focusComponent(addDefPnl.validFrom)
      /* To avoid the Warning "Do you want to navigate away from this page */
      target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
      defModal.show(target)
    } catch { case e: Throwable => log.error("",e) }
  }

  val defWmc = new WebMarkupContainer("osgDefwmc")
  defWmc.setOutputMarkupId(true)
  osGroupForm.add(defWmc)

  //=====start====================

  /* Create table header List */
  var osgdLinkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  defWmc add createDefIndicatingAjaxLink("OSGDIdLink", osgdLinkMap, classOf[Int])
  defWmc add createDefIndicatingAjaxLink("OSGDValidFromLink", osgdLinkMap, classOf[Int])
  defWmc add createDefIndicatingAjaxLink("OSGDValidTillLink", osgdLinkMap, classOf[Int])
  defWmc add createDefIndicatingAjaxLink("OSGDCommentLink", osgdLinkMap, classOf[Int])
  defWmc add createDefIndicatingAjaxLink("OSGDHolidayShiftFlagLink", osgdLinkMap, classOf[Int])
  defWmc add createDefIndicatingAjaxLink("OSGDEditLink", osgdLinkMap, classOf[Int])
  defWmc add createDefIndicatingAjaxLink("OSGDDelLink", osgdLinkMap, classOf[Int])

  /* To handle ajax links click operation */
  def createDefIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        tempDefLiBuf.clear(); tempDefLiBuf.appendAll(_chaildList)
        _chaildList.clear
        var sortingAlg = this.getId() match {
          case ("OSGDIdLink") if ascendingSort => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => a1.rowId < a2.rowId          
          case ("OSGDIdLink") => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => a1.rowId > a2.rowId          
          case ("OSGDValidFromLink") if ascendingSort => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => a1.validFrom.after(a2.validFrom)
          case ("OSGDValidFromLink") => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => a2.validFrom.after(a1.validFrom)
          case ("OSGDValidTillLink") if ascendingSort => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => 
            ((Option(a1.validTill).getOrElse(new Date())).compareTo(Option(a2.validTill).getOrElse(new Date()))) > 0          
          case ("OSGDValidTillLink") => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => 
            ((Option(a2.validTill).getOrElse(new Date())).compareTo(Option(a1.validTill).getOrElse(new Date()))) > 0 	      
          case ("OSGDCommentLink") if ascendingSort => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => if (a1.comment == null) true else if (a2.comment == null) false else if (a1.comment < a2.comment) true else false
          case ("OSGDCommentLink") => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => if (a1.comment == null) false else if (a2.comment == null) true else if (a1.comment > a2.comment) true else false
          case ("OSGDHolidayShiftFlagLink") if ascendingSort => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => if (a1.NoholidayShift == null) false else if (a2.NoholidayShift == null) false else if (a1.NoholidayShift < a2.NoholidayShift) true else false
          case _ => (a1: OSGroupDefEntity, a2: OSGroupDefEntity) => true
        } //end of match	    

        ascendingSort = !ascendingSort
        _chaildList.appendAll(tempDefLiBuf.sortWith(sortingAlg))
        target.add(defWmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Data provider and Data view for the table */
  var defLdv = new ListDataProvider[OSGroupDefEntity](_chaildList)
  var defDataView = prepareDefDataView(defLdv)

  defWmc.add(defDataView)
  /* To handle the page navigation for the table */

  defWmc.add(new TableClickSelectionBehavior("#osgDeftable"))
  defWmc.add(new TableHighlightBehavior("#osgDeftable"))
  var selectedChildItemNo = 0
  def getSelectedChildItemNo() = selectedChildItemNo

  def onClickAction(target: AjaxRequestTarget, item: Item[OSGroupDefEntity]) {
    selDef = item.getModelObject
    /* If def is null get the first def */
    if (selDef == null && selGroup.lbDefs.size > 0) selDef = selGroup.lbDefs.head
    session.capture.put(session.os_sel_grp_def, selDef)
  }

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareDefDataView(ldv: ListDataProvider[OSGroupDefEntity]): DataView[OSGroupDefEntity] = {
    var defDataView = new DataView[OSGroupDefEntity]("OSGDTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[OSGroupDefEntity]) {
//#W6S        
        val wmc = new RowWMC("OSGDRowWmc", item)
//        val wmc = new RowWMC("OSGDRowWmc", item,
//          (target: AjaxRequestTarget, item: Item[OSGroupDefEntity]) => {},
//          getSelectedChildItemNo)
//#W6E        
        val osgdEntity = item.getModelObject()
        item add wmc

        /* To capture the selected row/object in the data view */
//        item.add(new AjaxEventBehavior("onclick") {
//          def onEvent(target: AjaxRequestTarget) {
//            selDef = item.getModelObject
//            
//            /* If def is null get the first def */
//		    if(selDef == null && selGroup.lbDefs.size > 0) selDef = selGroup.lbDefs.head      
//		    session.capture.put(session.os_sel_grp_def, selDef)
//          }
//        })
        item.add(new AjaxEventBehavior("onclick") {
          override def updateAjaxAttributes(attributes: AjaxRequestAttributes) {
            super.updateAjaxAttributes(attributes)
            attributes.setAllowDefault(true)
          }
          def onEvent(target: AjaxRequestTarget) {
            onClickAction(target, item)
          }
        })

        /* Wicket binding and column binding value object */
        var lblDefId = getMSLabel("OSGDId", VarModel(osgdEntity.rowId), osgdEntity)
        var lblDefValidFrom = getMSLabel("OSGDValidFrom", VarModel(DateUtil.formatDate(osgdEntity.validFrom)), osgdEntity)
        var lblDefValidTill = getMSLabel("OSGDValidTill", VarModel(DateUtil.formatDate(osgdEntity.validTill)), osgdEntity)
        var lblDefComment = getMSLabel("OSGDComment", VarModel(osgdEntity.comment, osgdEntity.comment_=), osgdEntity)
        var lblDefHolidayShift = MSCheckBox("OSGDHolidayShift", VarModel(osgdEntity.NoholidayShift,osgdEntity.NoholidayShift_=))
 
        wmc.add(lblDefId.setVisible(osgdLinkMap.get("OSGDIdLink").get.isVisible))
        wmc.add(lblDefValidFrom.setVisible(osgdLinkMap.get("OSGDValidFromLink").get.isVisible))
        wmc.add(lblDefValidTill.setVisible(osgdLinkMap.get("OSGDValidTillLink").get.isVisible))
        wmc.add(lblDefComment.setVisible(osgdLinkMap.get("OSGDCommentLink").get.isVisible))
        wmc.add(lblDefHolidayShift.setVisible(osgdLinkMap.get("OSGDHolidayShiftFlagLink").get.isVisible))
       
        wmc.add(renderOSGroupDefEditImage("OSGDEdit", item))
        wmc.add(renderOSGroupDefDelImage("OSGDDel",   item))
      }
    } //end of DataView
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
if(userPreferedRows!=0)pageSize=userPreferedRows
    defDataView setItemsPerPage (pageSize)
    defDataView
  } //end of creating a DataView.

  /**
   * To add the new PAXD Supplier to the data view.
   */
//#W6S  
//  var openAddDefDialog = new MSAjaxLink("AddOSGroupDef")  {
//    private val serialVersionUID: Long = 1L
//    def onClick(target: AjaxRequestTarget) = {
//      /* To open a model dialog */
//      var addDefEnty = OSGroupDefEntity(None, None, "", "", DateUtil.getNextDayDate(), null)      
//      openDefDialog(target, addDefEnty, ADD_MODE)
//    } //end of onClick
//
//    def onError(target: AjaxRequestTarget) = {}
//    
//    override def onConfigure() = { 
//      super.onConfigure()
//      setEnabled(canEnable)
//    }
//  };
  val openAddDefDialogOnClick = (target: AjaxRequestTarget) => {
      var addDefEnty = OSGroupDefEntity(None, None, "", "",false, DateUtil.getNextDayDate(), null)      
      openDefDialog(target, addDefEnty, ADD_MODE)
    }
  val openAddDefDialog = MSAjaxLink("AddOSGroupDef", openAddDefDialogOnClick, defWmc)(MSCompSettings(() => true, () => canEnable))
//#W6E  
  defWmc add openAddDefDialog
  //========end =======================  

  /**
   * To add the edit button to the Group DataView component column.
   */
  def renderOSGroupEditImage(markupid: String, item: Item[OSGroupEntity]): MSAjaxLink[_] = {
//#W6S    
//    val ajButton = new MSAjaxLink(markupid) {
//      def onClick(target: AjaxRequestTarget): Unit = {
//        selGroup = item.getModelObject()    
//        openGroupDialog(target, EDIT_MODE)
//      } //end of onSubmit
//      def onError(target: AjaxRequestTarget) = {}
//      override def onConfigure() = {
//        super.onConfigure
//        setEnabled(canEnable)
//      }
//    };
    val ajButtonOnClick = (target: AjaxRequestTarget) => {
        selGroup = item.getModelObject()    
        openGroupDialog(target, EDIT_MODE)
      }
    val ajButton = MSAjaxLink(markupid, ajButtonOnClick, item)(MSCompSettings(() => true, () => canEnable))
    ajButton
  } //end of renderImage

  /**
   * To add the delete button to the Group DataView component column.
   */
//#W6S  
//  def renderOSGroupDelImage(markupid: String, item: Item[OSGroupEntity]): MSAjaxLink[Nothing] = {
//    val ajButton = new MSAjaxLink(markupid) {
//      def onClick(target: AjaxRequestTarget): Unit = {
//        deleteGroup(target, item.getModelObject())
//      } //end of onClick
//      def onError(target: AjaxRequestTarget) = {}
//
//      override protected def onConfigure() = {
//        super.onConfigure
//        setVisibilityAllowed(item.getModelObject().lbDefs.size <= 0)
//        setEnabled(canEnable)
//      }
//
//      /* To get the confirmation dialog before delete the record */
//      override def getAjaxCallDecorator(): IAjaxCallDecorator = {
//        new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
//          override def preDecorateScript(script: CharSequence): CharSequence = {
//            var conMsg = mainPage.getKeyVal("deleteConfirmation")
//            "if(!confirm('" + conMsg + "')) return false;" + script;
//          }
//        };
//      } //end of getAjaxCallDecorator  		
//    };
//
//    ajButton
//  } //end of renderImage
  def renderOSGroupDelImage(markupid: String, item: Item[OSGroupEntity]): MSAjaxLink[_] = {
    val ajButtonOnClick = (target: AjaxRequestTarget) => { val result = deleteGroup(target, item.getModelObject()) }
    val ajButton = MSAjaxLink(markupid, ajButtonOnClick)(
         MSAjaxSettings(ConfirmationListener(mainPage, "deleteConfirmation"), 
             MSCompSettings(() => item.getModelObject().lbDefs.size <= 0, () => canEnable)))
      /* To get the confirmation dialog before delete the record */
//    ajButton.ajaxSettings.aclList.+:(ConfirmationBehavior(mainPage, "deleteConfirmation"))
    ajButton
  } //end of renderImage
//#W6E  

  /**
   * To add the button (delete) to the DataView component column.
   */
  def renderOSGroupDefEditImage(markupid: String, item: Item[OSGroupDefEntity]): MSAjaxLink[_] = {
//#W6S
//    val ajButton = new MSAjaxLink(markupid) {
//      def onClick(target: AjaxRequestTarget): Unit = {
//        selDef = item.getModelObject()
//        /* To open a model dialog */
//        openDefDialog(target, UFMUtils.deepCopy(selDef), EDIT_MODE)
//      } //end of onSubmit
//      def onError(target: AjaxRequestTarget) = {}
//
//      override protected def onConfigure() = {
//        super.onConfigure()
//        setVisibilityAllowed(true)
//        setEnabled(canEnable)
//      }
//    };
    val ajButtonOnClick = (target: AjaxRequestTarget) => {
        selDef = item.getModelObject()
        /* To open a model dialog */
        openDefDialog(target, UFMUtils.deepCopy(selDef), EDIT_MODE)
      }
    val ajButton = MSAjaxLink(markupid, ajButtonOnClick)(MSCompSettings(() => true, () => canEnable))
//#W6E    
    ajButton
  } //end of renderImage

  /**
   * To add the button (delete) to the DataView component column.
   */
  //#W6S
//  def renderOSGroupDefDelImage(markupid: String, item: Item[OSGroupDefEntity]): MSAjaxLink[Nothing] = {
//    val ajButton = new MSAjaxLink(markupid) {
//      def onClick(target: AjaxRequestTarget): Unit = {        
//        selDef = item.getModelObject
//        val noOfAssignedArts = selDef.assignedArtCount
//        if(noOfAssignedArts != None && noOfAssignedArts.get > 0) {
//          /* Articles exists, def can't be deleted*/
//          mainPage.showInfo("osDefCannotDeleteArtExists", target)
//        } else { delDef(target, selDef) }        
//      }//end of onSubmit
//      def onError(target: AjaxRequestTarget) = {}
//      
//      override protected def onConfigure() = {
//        super.onConfigure()
//        setEnabled(canEnable)
//      }
//
//      /* To get the confirmation dialog before delete the record */
//      override def getAjaxCallDecorator(): IAjaxCallDecorator = {
//        new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
//          override def preDecorateScript(script: CharSequence): CharSequence = {
//            var conMsg = mainPage.getKeyVal("deleteConfirmation")
//            "if(!confirm('" + conMsg + "')) return false;" + script;
//          }
//        };
//      } //end of getAjaxCallDecorator  		
//    };
//    
//    ajButton
//  }//end of renderImage
  def renderOSGroupDefDelImage(markupid: String, item: Item[OSGroupDefEntity]): MSAjaxLink[_] = {
    val ajButtonOnClick = (target: AjaxRequestTarget) => {        
        selDef = item.getModelObject
        val noOfAssignedArts = selDef.assignedArtCount
        if(noOfAssignedArts != None && noOfAssignedArts.get > 0) {
          /* Articles exists, def can't be deleted*/
          mainPage.showInfo("osDefCannotDeleteArtExists", target)
        } else { val result = delDef(target, selDef) }        
      }//end of onClick
    val ajButton = MSAjaxLink(markupid, ajButtonOnClick)(
        MSAjaxSettings(ConfirmationListener(mainPage, "deleteConfirmation"), MSCompSettings(() => true, () => canEnable)))
      /* To get the confirmation dialog before delete the record */
//    ajButton.ajaxSettings.aclList.+:(ConfirmationBehavior(mainPage, "deleteConfirmation"))
//    ajButton add ConfirmationBehavior(mainPage, "deleteConfirmation")
    ajButton
  }//end of renderImage 
  
//#W6E  
  
  /**
   * To create a new os group
   */
  def addNewGroup(target: AjaxRequestTarget): Boolean = {
    var result = false
    try {
      var newGroup = OSGroupEntity(None, newGroupName.trim(), None)
      newGroup.puar_=(mainPage.yellowPanel.vPuar.toInt)
      newGroup.resetChangeType; newGroup.setChangeType(StateChangeType.ADD);
      
      if (newGroup != null && osGlue.insertOSGroup(newGroup, loggedInUserId)) {
        mainPage.showInfo("saveOSGroupSuccess", target)
        doRefresh(target)   
        result = true
      } else {
       mainPage.showError("saveOSGroupFailed", target)
      }//end of null check before save      
    } catch {
      case e: Exception => {
        log.error("create New Group failed, reason:" ,e)
        mainPage.showErrorMsg(mainPage.getKeyVal("saveOSGroupFailed") + e.getMessage(), target)
      }
    } //end of try

    result
  } //end of addNewGroup

  /**
   * To edit the existing os group
   */
  def editGroup(target: AjaxRequestTarget): Boolean = {
    var result = false
    try {
      if (selGroup != null && !this.newGroupName.trim.equals("") &&
        !(selGroup.name.trim().equals(this.newGroupName))) {
        selGroup.name = this.newGroupName
        selGroup.resetChangeType; selGroup.setChangeType(StateChangeType.UPDATE);
        if (selGroup != null && osGlue.updateOSGroup(selGroup, loggedInUserId)) {
          mainPage.showInfo("editOSGroupSuccess", target)
          doRefresh(target)
          result = true
        } else {
          mainPage.showError("editOSGroupFailed", target)
        } //end of null check before save
      }
    } catch {      
      case e: Exception => {
        mainPage.showErrorMsg(mainPage.getKeyVal("editOSGroupFailed") + e.getMessage(), target)
        log.error("edit OS Group failed, reason:" ,e) 
      }      
    }
    result
  } //end of editGroup

  /**
   * To delete the os group
   */
  def deleteGroup(target: AjaxRequestTarget, delGroup: OSGroupEntity): Boolean = {
    var result = false
    try {
      selGroup = delGroup
      log.debug("To be deleted Group:" + selGroup)
      /* If id is not null delete from the DB */
      selGroup.resetChangeType; selGroup.setChangeType(StateChangeType.DELETE);
     // DateUtil.toSqlDate(mainPage.yellowPanel.vValidFrom)
     var oneDayefore=DateUtil.getPriviousDayDate( DateUtil.getDate(mainPage.yellowPanel.vValidFrom))
      if (selGroup != null && selGroup._id != None && osGlue.prepareForDeleteOSGroup(selGroup, DateUtil.toSqlDate(oneDayefore))) {
        mainPage.showInfo("deleteOSGroupSuccess", target)
        doRefresh(target)
        result = true
      } else {
        mainPage.showError("deleteOSGroupFailed", target)
      } //end of null check before save
    } catch {
      case e: Exception => {
        mainPage.showErrorMsg(mainPage.getKeyVal("editOSGroupFailed") + e.getMessage(), target)
        log.error("edit OS Group failed, reason:" ,e)
      }
    }
    result
  } // end of deleteGroup

  /**
   * To add a new os group definition
   */
  def addNewDef(target: AjaxRequestTarget,  newDefEnty: OSGroupDefEntity): Boolean = {
    var result = false
    try {
      if (selGroup != null && newDefEnty != null) {
        newDefEnty.groupID_=(selGroup._id)
        newDefEnty.resetChangeType; newDefEnty.setChangeType(StateChangeType.ADD);
        /* Add and set to the parent */
        selGroup.lbDefs.append(newDefEnty)
        val errMessage = osGlue.doInsertOSDefinition(selGroup, loggedInUserId)
        if (errMessage.toString().contains("MDERR:")) {
          mainPage.showErrorMsg(mainPage.getKeyVal("OSArticlesMissingValidity") + ": "+errMessage.toString().substring(6), target)
          selGroup.lbDefs.-=(newDefEnty)
          result = false
        } else if(errMessage.toString()contains("OLERR:")) {
          mainPage.showErrorMsg(mainPage.getKeyVal("OSOverLappingValidity") + ": "+errMessage.toString().substring(6), target)
          selGroup.lbDefs.-=(newDefEnty)
          result = false
        } else {
        _chaildList.clear()
        _chaildList.appendAll(selGroup.lbDefs)
        val selGrpID = selGroup.disID
        doRefresh(target)
        /* To get the selected osgroup after refresh */
        val osgForValidationLb = _masterList.filter(_.disID.equals(selGrpID))
        if (osgForValidationLb.size > 0) {
          val sbValidation = validation.isConsecutiveOSDefDate(osgForValidationLb.get(0))
          if (sbValidation.length() > 0) {
            mainPage.showInfo(sbValidation.toString(), target)
            mainPage.showInfo("OSDefTimeGap", target)
          } //end of length check.
        }
          //        doRefresh(target)       
          result = true
        mainPage.showInfo("saveOSGDefSuccess", target)
        }
      } else {
        mainPage.showError("saveOSGDefFailed", target)
      } //end of null check
    } catch {
      case e: Exception => {
        mainPage.showErrorMsg(mainPage.getKeyVal("saveOSGDefFailed") + e.getMessage(), target)
        log.error("create New os definition failed, reason:" ,e)
      }
    }
    result
  } //end of addNewDef 

  /**
   * To edit the existing group definition
   */
  def editDef(target: AjaxRequestTarget, editedDefEnty: OSGroupDefEntity): Boolean = {
    var result = false
    try {
      if (selGroup != null && selDef != null) {
    	val selDefValidTill = Option(selDef.validTill).getOrElse(DateUtil.infiniteUtilDate)
    	val editedDefValidTill = Option(editedDefEnty.validTill).getOrElse(DateUtil.infiniteUtilDate)
        if (selDefValidTill.compareTo(editedDefValidTill) == 0) {
          /* No change of ValidTill date, so update the comment and no need to call the procedure */
          selDef.validTill_=(editedDefEnty.validTill)
          selDef.comment_=(editedDefEnty.comment)
          selDef.NoholidayShift_=(editedDefEnty.NoholidayShift)
          selDef.resetChangeType; selDef.setChangeType(StateChangeType.UPDATE);
          /* Glue call, just to update the comment filed, no need to do refresh */
          osGlue.updateOSGDef(selDef, loggedInUserId, null)
          target.add(defWmc)
          result = true
          mainPage.showInfo("editOSGDefSuccess", target)
        } else {
//          var sbArtValidity = new StringBuffer("")
//          if (selDefValidTill.compareTo(editedDefValidTill) > 0) {
//            val temp = selGroup.lbDefs.filter(_.validFrom.compareTo(DateUtil.getNextDayDate(selDefValidTill)) == 0)
//            if (temp.size == 0) sbArtValidity.append(validation.isArticlePeriodValid(editedDefEnty))
//          }
//          if (sbArtValidity.length() > 0) {
//            mainPage.showErrorMsg(sbArtValidity.toString(), target)
//            result = false
//          } else {
          /* There is a change in ValidTill date, so call the procedure */
          selDef.validTill_=(editedDefEnty.validTill)
          selDef.comment_=(editedDefEnty.comment)
          selDef.NoholidayShift_=(editedDefEnty.NoholidayShift)
          selDef.resetChangeType; selDef.setChangeType(StateChangeType.UPDATE);
        	val errMessage = osGlue.doUpdateOSDefinition(selGroup, loggedInUserId)
        	if (errMessage.toString().contains("MDERR:")) {
        	  mainPage.showErrorMsg(mainPage.getKeyVal("OSArticlesMissingValidity") + ": "+errMessage.toString().substring(6), target)
        	  result = false
         	} else if(errMessage.toString()contains("OLERR:")) {
            mainPage.showErrorMsg(mainPage.getKeyVal("OSOverLappingValidity") + ": "+errMessage.toString().substring(6), target)
            result = false
        	} else {
        	mainPage.showInfo("editOSGDefSuccess", target)
        	result = true
          }
//          }
          if (result) doRefresh(target)
        } //end of date change check.
      } else {
        mainPage.showError("editOSGDefFailed", target)
      } //end of null check
    } catch {
      case e: Exception => {
        mainPage.showErrorMsg(mainPage.getKeyVal("editOSGDefFailed") + e.getMessage(), target)
        log.error("Modify the existing OS Group def failed, reason:" ,e)
      }
    } //end of try
    result
  } //end of addNewDef

  /**
   * To delete the selected group definition
   */
  def delDef(target: AjaxRequestTarget, delDefEnty: OSGroupDefEntity): Boolean = {
    var result = false
    try {
      selDef.resetChangeType; selDef.setChangeType(StateChangeType.DELETE);
      var oneDayefore=DateUtil.getPriviousDayDate( DateUtil.getDate(mainPage.yellowPanel.vValidFrom))
      //prepareTodeleteOSGDef
      if (osGlue.prepareTodeleteOSGDef(selDef, DateUtil.toSqlDate(oneDayefore))) {
        populateChildRecords(target, selGroup.lbDefs.-=(delDefEnty))
        /* If all child records are removed we need to show delete button for that group*/
        if (selGroup.lbDefs.size <= 0) target.add(groupWmc)
//        mainPage.buttonPanel.setResendBtnStatus(false, target)
        result = true
         
        mainPage.showInfo("deleteOSGDefSuccess", target)
        
        val sbValidation = validation.isConsecutiveOSDefDate(selGroup)
        if( sbValidation.length() > 0) {
          mainPage.showInfoMsg(sbValidation.toString(), target)
          mainPage.showInfo("OSDefTimeGap", target)
        }//end of length check.
      } else {
        mainPage.showError("deleteOSGDefFailed", target)
      }
    } catch {      
      case e: Exception => {
       mainPage. showErrorMsg(mainPage.getKeyVal("deleteOSGDefFailed") + ":" + e.getMessage(), target)
        log.error("Delete selected OS Group def failed, reason:" ,e) 
      }
    } //end of try
    result
  } //end of addNewDef
  
  /**
   * Method to respond for button panel save.
   */
  def doRefresh(target: AjaxRequestTarget) {
    log.debug("OSG refresh is triggered:" + _masterList)
    log.info(s"${RootAppConstants.TRANS_BEGIN} OSG refresh process started")
    try {
      mainPage.removeMsg(target)
      /* Reload the values from the data base, and refresh 
       * the target by giving the main container */
      _masterList.clear();  delMap.clear();
      _masterList.appendAll(getEntityData.sortBy(_.name))
      target.add(groupWmc)
      if (_masterList.size > 0) {        
        _masterList.foreach(_.osGlue_=(osGlue))        
        selGroup = _masterList.head
        populateChildRecords(target, selGroup.lbDefs)
      } else {
        populateChildRecords(target, new ListBuffer[OSGroupDefEntity])
      }      
    } catch {
      case e: Exception => {
        log.error("OSG refresh failed, reason:" ,e)
        mainPage.showErrorMsg(mainPage.getKeyVal("reloadOSGroupIsFailed") + ":" + e.getMessage(), target)
      }
    } //end of try
    log.info(s"${RootAppConstants.TRANS_END} OSG refresh process Ended")
  } //end of save click
  
  /** Adding the Group list pager */
  var grpListPager = new MSPagingNavigatorWithSizeControl("pager", groupDataView, osgdLinkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
      /*  When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time. */ 
     mainPage.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName)  {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      doInitialize
      target add groupWmc
    } // end of onAjaxEvent 
  }
  grpListPager.colSelectLnk.setVisible(false)
  groupWmc.add(grpListPager)
 
  

  /**
   * Method to respond for button panel save.
   */
  def doResend(target: AjaxRequestTarget) {    
    try {
      log.debug("OSG resend is triggered:" + _masterList)	
    } catch {
      case e: Exception => {
        log.error("OSG resend failed, reason:" ,e)
      }
    }
  } //end of save click  

  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: OSGroupEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = (
        this.add(if (entity.isNew) getRedAttModifier() else getDefaultAttModifier()))
    }
    msLbl
  } //getMSLabel

  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: OSGroupDefEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = (
        this.add(if (entity.getChangeType == StateChangeType.ADD ||
          entity.getChangeType == StateChangeType.UPDATE) getRedAttModifier() else getDefaultAttModifier()))
    }
    msLbl
  } //getMSLabel

  /**
   * To set the blue color font to selected row.
   */
  def getDefaultAttModifier(): AttributeModifier = {
    var style = "color:black;"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   * To set the red color font to unselected row.
   */
  def getRedAttModifier(): AttributeModifier = {
    var style = "color:red;"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   * To get the test data, list of OSGroupEntity
   */
  def getEntityData: List[OSGroupEntity] = {
    var liResult: List[OSGroupEntity] = List()
    try {
      log.debug(" Filter params:" + mainPage.yellowPanel.vPuar + " " + mainPage.yellowPanel.vValidFrom)
      liResult = osGlue.loadAllOSGorups(mainPage.yellowPanel.vPuar.toInt, DateUtil.toSqlDate(mainPage.yellowPanel.vValidFrom))      
      log.debug("No of fetched items:" + liResult.size)
    } catch {
      case e: Exception => log.error("getEntity data for OSGroup is faild:" ,e)
    }

    liResult
  } //end of getEntityData
  
   /** To get the OSGroupScreen object */
  def getMainPage: OSGroupScreen = mainPage
}//end of class.