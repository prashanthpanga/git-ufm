package net.metrosystems.ufm.projectarticle.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import scala.collection.mutable.LinkedHashMap
import scala.math.round
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.{ MSAjaxLink, MSIndicatingAjaxLink }
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.projectarticle.entity.ProjectArtEntity
import net.metrosystems.ufm.projectarticle.ProjectArtScreen
import net.metrosystems.ufm.common.util.articlesearch.comp.ArtSearchPanel
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.textfield.MSRichCurrTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.model.Model
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.ufm.project.ProjectScreen
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.projectarticle.entity.ProjectArtEntity
import org.apache.wicket.markup.ComponentTag
import scala.collection.immutable.Map


class ProjectArtPanel(id: String, var artList: List[ProjectArtEntity], ms: ProjectArtScreen) extends Panel(id) {

  /**To capture the page number of Article list data view pager */
  var currArtListPage = 1
  /** Size of the page in page navigator for article list data view */
  var pageSize = 20

  var currArtIndex = -1
  /** To decide whether all articles are selected or not */
  var selectAll = false
  /** To decide whether an article row is editable or not*/
  var isEditEnable = false

  /**Calling the isEditable*/
  isEditable

  /**main list*/
  var masterList = ListBuffer[ProjectArtEntity]()
  /** Temp list will be used for sorting */
  var tempProArtLiBuf = ListBuffer[ProjectArtEntity]()

  def sortingEntities() = {
    masterList.clear()
    masterList.++=:(artList)
    /**sorting the articles based on quantity*/
  } //end of sortingEntities

  /** Depends upon this method Edit button in project art panel enable or disable */
  def isEditable() {
    isEditEnable = if (ms.isFullAccess && ms.proArtGlue.proEnty.status != RootAppConstants.CLOSED) true else false
  }

  /**Calling the sorting*/
  sortingEntities

  var selectedRow: ProjectArtEntity = null

  doInitialize
  setProjectArtPage

  val proArtLsForm = new Form("proArtLsForm")
  add(proArtLsForm)
  proArtLsForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")

  mainwmc.setOutputMarkupId(true)
  proArtLsForm.add(mainwmc)

  /**
   * Create Header List
   * The Header is created by adding AJAX Links to a WebMarkupContainer
   * Additionally we add the IDs of the Links to a ListMap
   * This ListMap is later used during the population of the data to decide if the column shall be visible or not
   * If the Header column is visible then the data column shall also be visible
   * and the other way round.
   */

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]()
  val activeSl = "SL" + RootApp.vl
  var isAllSelected = false

  val headCheck = MSAjaxCheckBox("headcheck", VarModel(isAllSelected, (bool: Boolean) =>
    {
      isAllSelected_=(bool); masterList.foreach(_.selected_=(isAllSelected))
    }), (target: AjaxRequestTarget) => { log.debug("headcheck" + isAllSelected); chkB4SelChkBx(target); target add mainwmc }, mainwmc)
    
  var isHeadchecksel= false
    
  val blockHeadCheck = MSAjaxCheckBox("IBCheadcheck",VarModel(isHeadchecksel, (bool: Boolean) =>
    {
      isHeadchecksel=(bool); masterList.foreach(_.isClosed_=(isHeadchecksel))
    }), (target: AjaxRequestTarget) => { log.debug("headcheck" + isAllSelected);  blockHeadCheckFunct(target); target add mainwmc }, mainwmc)((MSCompSettings(() => true, () => isEditEnable)))

    val blockHeadCheckList =masterList.filter(_.isClosed == true )
    if(blockHeadCheckList.size == masterList.size) isHeadchecksel =true else isHeadchecksel =false
    
    
  mainwmc add createIndicatingAjaxLink("sortNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artSubsysNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artDescLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sizeTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("cbbLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("infoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bcSetLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("EditLink", linkMap, false)
  mainwmc add createIndicatingAjaxLink("blockLink", linkMap)
  mainwmc add createIndicatingAjaxLink("OSLink", linkMap, false)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable], addToMap: Boolean = true) = {
    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true

    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /** Clear and append the existing mainPage list to temp list*/
        tempProArtLiBuf.clear(); tempProArtLiBuf.appendAll(masterList); masterList.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/

        var sortingAlg = this.getId() match {

          case ("sortNoLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) =>
            if (a1.sortNo == null) false else if (a2.sortNo == null) true else if (a1.sortNo < a2.sortNo) true else false
          case ("sortNoLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) =>
            if (a1.sortNo == null) true else if (a2.sortNo == null) false else if (a1.sortNo > a2.sortNo) true else false
          
          case ("artNoLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artNo < a2.artNo) true else false
          case ("artNoLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artNo > a2.artNo) true else false

          case ("varnoLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.varNo < a2.varNo) true else false
          case ("varnoLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.varNo > a2.varNo) true else false

          case ("bundleNoLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.gebiNo < a2.gebiNo) true else false
          case ("bundleNoLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.gebiNo > a2.gebiNo) true else false

          case ("artSubsysNoLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.subsysNo < a2.subsysNo) true else false
          case ("artSubsysNoLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.subsysNo > a2.subsysNo) true else false
          
          case ("artDescLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artDesc < a2.artDesc) true else false
          case ("artDescLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artDesc > a2.artDesc) true else false
          
          case ("sortTextLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artSort < a2.artSort) true else false
          case ("sortTextLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artSort > a2.artSort) true else false
          
          case ("sizeTextLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artSize== null || a2.artSize == null) true else if (a1.artSize < a2.artSize) true else false
          case ("sizeTextLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artSize== null || a2.artSize == null) true else if (a1.artSize > a2.artSize) true else false
          
          case ("cbbLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.cbb < a2.cbb) true else false
          case ("cbbLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.cbb > a2.cbb) true else false

          case ("infoLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) =>
            if (a1.info == null) false else if (a2.info == null) true else if (a1.info < a2.info) true else false
          case ("infoLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) =>
            if (a1.info == null) true else if (a2.info == null) false else if (a1.info > a2.info) true else false

          case ("bcSetLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.bcSet < a2.bcSet) true else false
          case ("bcSetLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.bcSet > a2.bcSet) true else false
          
          case ("blockLink") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.isClosed < a2.isClosed) true else false
          case ("blockLink") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.isClosed > a2.isClosed) true else false

          case _ => (a1: ProjectArtEntity, a2: ProjectArtEntity) => true
        } //end of match

        /**switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        masterList.appendAll(tempProArtLiBuf.sortWith(sortingAlg))

        /** tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)
 
    msiAjaxLink.setOutputMarkupId(true)
    if (id.equalsIgnoreCase("slLnk")) msiAjaxLink.add(new MSLabel("activeSl", VarModel(activeSl)))
    if(addToMap) linkMap += (id -> msiAjaxLink) //you shouldn't be able to deselect these columns from being displayed
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /** To create the article list data view */
  var ldv = new ListDataProvider[ProjectArtEntity](masterList)

  var proArtListDataView = new DataView[ProjectArtEntity]("proArtList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[ProjectArtEntity]) {
      /**Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      /** To capture the selected row/object in the data view */
      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          selectedRow = item.getModelObject()
          target.add(ms.btnPanel.wmc)
        }
      })

      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */

      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = masterList.indexOf(selectedRow)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })

      wmc.setOutputMarkupId(true)
      item add wmc

      val proArtEnty = item.getModelObject()
      proArtEnty.styleClass match {
        case RootAppConstants.STYLE_ACTIVE_TOMORROW => wmc.add(getActive2AttModifier())
        case RootAppConstants.STYLE_DELETED => wmc.add(getReAssignAttModifier())
        case RootAppConstants.STYLE_TO_BE_DELETED => wmc.add(getToBeDelAttModifier())
        case _ => {}
      }

      /**
       * Creating columns for the master record in the article table.
       * dummy columns are necessary, as some columns will have no values in the master record,
       * but it is needed to be able to hide and show the columns.
       */
      MSAjaxCheckBox("check", VarModel(proArtEnty.selected, proArtEnty.selected_=), (target: AjaxRequestTarget) => {
        chkB4SelChkBx(target)
      }, wmc)
      wmc.add(new MSLabel("sortNo", VarModel(proArtEnty.sortNo)).setVisible(linkMap.get("sortNoLnk").get.isVisible))
      wmc.add(new MSLabel("artNo", VarModel(proArtEnty.artNo)).setVisible(linkMap.get("artNoLnk").get.isVisible))
      wmc.add(new MSLabel("varnr", VarModel(proArtEnty.varNo)).setVisible(linkMap.get("varnoLnk").get.isVisible))
      wmc.add(new MSLabel("bundleNr", VarModel(proArtEnty.gebiNo)).setVisible(linkMap.get("bundleNoLnk").get.isVisible))
      wmc.add(new MSLabel("artSubSysNo", VarModel(if(proArtEnty.subsysNo==0)"" else proArtEnty.subsysNo )).setVisible(linkMap.get("artSubsysNoLnk").get.isVisible))

      wmc.add(new MSLabel("artDesc", VarModel(proArtEnty.artDesc)).setVisible(linkMap.get("artDescLnk").get.isVisible))
      wmc.add(new MSLabel("artSort", VarModel(proArtEnty.artSort)).setVisible(linkMap.get("sortTextLnk").get.isVisible))
      wmc.add(new MSLabel("artSize", VarModel(proArtEnty.artSize)).setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      wmc.add(new MSLabel("cbb", VarModel(proArtEnty.cbb)).setVisible(linkMap.get("cbbLnk").get.isVisible))

      wmc.add(getMSLabel("info", VarModel(proArtEnty.info), proArtEnty,linkMap.get("infoLnk").get.isVisible).setVisible(linkMap.get("infoLnk").get.isVisible))
      var infoMSCSettings = MSCompSettings(() => if(linkMap.get("infoLnk").get.isVisible) proArtEnty.isWriteMode else false, () => true)
      val infoTxt = textBox("infoTxt", VarModel(proArtEnty.info, proArtEnty.info_=), classOf[String], infoMSCSettings, proArtEnty, item)
      wmc.add(infoTxt)
      
      wmc.add(new MSCheckBox("bcSet", VarModel(proArtEnty.bcSet)).setVisible(linkMap.get("bcSetLnk").get.isVisible))
         
      
       MSAjaxCheckBox("block", VarModel(proArtEnty.isClosed, proArtEnty.isClosed_=), (target: AjaxRequestTarget) => {
        proArtEnty.changeType = StateChangeType.UPDATE
          ms.btnPanel.setButtonStatus("SAVE")
          target.add(ms.btnPanel.wmc)   
      }, wmc)((MSCompSettings(() => true, () => isEditEnable))).setVisible(linkMap.get("blockLink").get.isVisible)
      
     
      
/*      var actSLMSCSettings = MSCompSettings(() => linkMap.get("slLnk").get.isVisible, () => proArtEnty.isWriteMode)
      wmc.add(new MSCheckBox("isActiveSl", VarModel(proArtEnty.isActiveSl)).setVisible(linkMap.get("slLnk").get.isVisible))
*/      
      var isEditDis = false
      var isReasnEnable = false
      var isEditVis = true
           
      val editBtnVis = setEditBtnVisble(proArtEnty)

      wmc.add(renderAAEditImage("aaEdit", item, editBtnVis._1))
      wmc.add(renderAAReassignImage("aaReasign", item,  editBtnVis._2))
      wmc.add(MSAjaxLink("aaEdit_Dis", doDisableFunc, doErrorFunc)(MSCompSettings(() => editBtnVis._3, () => false)))
      wmc.add(renderOSImage("gotoOS", item))

      item add wmc
    } //end of populateItem
  } //end of art list DataView object
  
  
  
  /**
   * To add the button (Edit) to the DataView component column.
   */
  def renderAAEditImage(markupid: String, item: Item[ProjectArtEntity], isEditEnable: Boolean): MSAjaxLink[_] = {
    //Get the model object value and perform deep copy
    val selChild = item.getModelObject()
    val editBtn = MSAjaxLink(markupid, editProArt(selChild), doErrorFunc)(MSCompSettings(() => isEditEnable, () => true))
    editBtn
  } //end of renderAAEditImage

  /**
   * To add the button (Reassign) to the DataView component column.
   */
  def renderAAReassignImage(markupid: String, item: Item[ProjectArtEntity], isReAsgnEnable: Boolean): MSAjaxLink[_] = {
    //Get the model object value and perform deep copy
    val selChild = item.getModelObject()
    val reAssignBtn = MSAjaxLink(markupid, doReassignProArt(selChild), doErrorFunc)(MSCompSettings(() => isReAsgnEnable, () => true))
    reAssignBtn
  } //end of renderAAEditImage
  /**
   * To add the button (Order Schema) to the DataView component column.
   */
  def renderOSImage(markupid: String, item: Item[ProjectArtEntity]): MSAjaxLink[_] = {
    //Get the model object value and perform deep copy
    val selChild = item.getModelObject()
    val OSBtn = MSAjaxLink(markupid, callOS(selChild), doErrorFunc)
    OSBtn
  } //end of renderAAEditImage

  /**
   * Called when re assign button is pressed.
   */
  def doReassignProArt(selEntity: ProjectArtEntity) = (target: AjaxRequestTarget) => {
    log.info("Project Article doReassignProArt() called......")
    ms.removeMsg(target)
    try {
      val ressaignresult = ms.getProjectArtGlue.doReassign(selEntity)
      if (!ressaignresult._1.isEmpty) { ms.validate.generateMsg(ressaignresult._1, ressaignresult._2, target) }
      ms.btnPanel.operation.doRefresh(target)
    } catch {
      case e: Exception => {
        log.error(" doReassignProArt() failed " ,e)
        ms.showErrorMsg("Reassign project Article  Operation Aborted ", target)
      }
    }
  } //end of doReassignProject

  /** Responds to the button panel OrderSchema button action */
  def callOS(entity: ProjectArtEntity) = (target: AjaxRequestTarget) => {
    log.debug("callOrderSchema() called......")
    var submitParameters: PageParameters = new PageParameters
    submitParameters.set("artnr", entity.artNo)
    submitParameters.set("varnr", entity.varNo)
    submitParameters.set("gebinr", entity.gebiNo)
    submitParameters.set("eksg", ms.selFLEnty.puar)
    submitParameters.set("paramPuar", ms.selFLEnty.puar)
    submitParameters.set("paramProName", ms.selFLEnty.proName)
    submitParameters.set("paramProId", ms.selFLEnty.proId)
    submitParameters.set("paramIbc",if (ms.selFLEnty.intradayType == null) "" else ms.selFLEnty.intradayType)
    submitParameters.set("paramSgNr", ms.selFLEnty.sgNr)
    submitParameters.set("paramAaArtNos", ms.selFLEnty.artNos)
    submitParameters.set("paramAaArtDesc", ms.selFLEnty.artDesc)
    submitParameters.set("isFromPoject", ms.isFromPoject)  
    //To differentiate whether it is from main screen or from filter 
    log.info("submitparameter In Project article while navigate to OS Details screen: " + submitParameters)
    ms.rootSession.capture.put(ms.rootSession.osd_sel_puar, ms.selFLEnty.puar)
    ms.setResponsePage(classOf[OSDetailsScreen], submitParameters)
  }

  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred in PM Screen***********") }
  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  proArtListDataView.setItemsPerPage(pageSize)
  proArtListDataView
  //end of createDataView  
  mainwmc.add(proArtListDataView)

  mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  mainwmc.add(new TableHighlightBehavior("#pageList"))

  /** Adding the article list pager */
  var proListPager = new MSPagingNavigatorWithSizeControl("pager", proArtListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>{
     /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
       To re render the screen with same columns when user launches the screen next time. */ 
     ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName) { 

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      //mainwmc.add(proArtListDataView)
      doInitialize
      target add mainwmc
      // First record in the current page is treated as selected parent this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  } //end of artListPager
  mainwmc.add(proListPager)

  val modalform = new Form("modalform")
  val modal = new MSModalWindow("proAddPanel")
  modalform add modal
  this add modalform

  /** Add article search functionality */

  def openModal(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }

  /**
   * To open the search article panel.
   */
  def callModalPanel(target: AjaxRequestTarget): Unit = {
    log.debug("Add article Modal Panel  called......")
    try {
      var articleSearch = new ArtSearchPanel(modal.getContentId(), modal, ms)
      modal.setInitialWidth(810)
      modal.setInitialHeight(570)
      modal.setContent(articleSearch)
      openModal(articleSearch, target)
    } catch { case e: Throwable => log.error("Add Article callModalPanel failed..."); throw e }

  }

   /** this method checks all article check boxes  if select head check in panel and vice-versa.*/
  def selectAllArts(target: AjaxRequestTarget): Unit = {
    if (!selectAll) {
      masterList.foreach(ele => ele.selected = true)
      selectAll = true
      ms.btnPanel.setButtonStatus("SELECTED")
    } else {
      masterList.foreach(ele => ele.selected = false)
      selectAll = false
      ms.btnPanel.setButtonStatus("INWORK")
    }
    target.add(mainwmc)
    target.add(ms.btnPanel.wmc)
  }

  /** This method enables the article row to edit when click on edit button.*/
  def editProArt(selEntity: ProjectArtEntity) = (target: AjaxRequestTarget) => {
    log.info("Edit project Article Operation  called......")
    selEntity.isWriteMode_=(true)
    isEditEnable = false
    ms.btnPanel.setButtonStatus("SAVE")
    target.add(ms.btnPanel.wmc)
    selEntity.setChangeType(StateChangeType.UPDATE)
    target.add(mainwmc)
  }
  
  /** This method is used to set Edit/reassign button Visibility  */
   def setEditBtnVisble(proArtEnty:ProjectArtEntity)={
     var isEditDis = false
      var isReasnEnable = false
      var isEditVis = true
      if (proArtEnty.terminationState == RootAppConstants.TERMINATION_STATE_TO_BE_DELETED) {
        isEditDis = false;  isReasnEnable = true; isEditVis = false
      } else if (isEditEnable) {
        isEditDis = false; isReasnEnable = false; isEditVis = true
      } else {
        isEditDis = true; isReasnEnable = false; isEditVis = false
      }
    (isEditVis,isReasnEnable,isEditDis)
  }

   /** This method is used to set button status in button panel based on selection of check boxes */
  def chkB4SelChkBx(target: AjaxRequestTarget) = if (!(masterList.filter(ele => (ele.changeType == StateChangeType.ADD | ele.changeType == StateChangeType.UPDATE)).size > 0)) {
    if (masterList.filter(_.selected).size > 0) ms.btnPanel.setButtonStatus("SELECTED") else ms.btnPanel.setButtonStatus("INWORK")
    target.add(ms.btnPanel.wmc)
  }
  
  
  /** This method is used to set button status in button panel based on selection of IBC headCheck boxes */
  def blockHeadCheckFunct(target: AjaxRequestTarget){
    if (masterList!= null || !masterList.isEmpty){
    masterList.foreach{ele =>
        ele.changeType = StateChangeType.UPDATE
      } 
    ms.btnPanel.setButtonStatus("SAVE")
    target.add(ms.btnPanel.wmc)
    }
    
  }
  

  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: ProjectArtEntity, visible: Boolean): MSLabel[T] = {
    var settings = MSCompSettings(() => {
      wid match {
        case ("palFact" | "promotion" | "info" ) => { if(visible) !entity.isWriteMode else false }
        case _ => visible
      }
    }, () => true, () => {
      entity.styleClass match {
        case RootAppConstants.STYLE_ACTIVE_TOMORROW => getActive2AttModifier()
        case RootAppConstants.STYLE_DELETED => getReAssignAttModifier()
        case RootAppConstants.STYLE_TO_BE_DELETED => getToBeDelAttModifier()
        case _ => {}
      }
    }) //end of MSLabel

    var msLbl = MSLabel[T](wid, model)(settings)

    msLbl
  } //getMSLabel
  
  /**
   * To set the blue color font to selected row.
   */
  def getReAssignAttModifier(): AttributeModifier = {
    var style = "background-color: #FEE43F"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   * To set the red color font to unselected row.
   */
  def getActive2AttModifier(): AttributeModifier = {
    var style = "background-color: #3399FF"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   * To set the red color font to unselected row.
   */
  def getToBeDelAttModifier(): AttributeModifier = {
    var style = "background-color: #FFA800"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   *  This method creates an ajax enabled input field
   */
  def textBox[T](markupid: String, model: IModel[T], cls: java.lang.Class[T], settings: MSCompSettings, enty: ProjectArtEntity, item: Item[ProjectArtEntity]): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, model, cls)(settings)

    if (markupid.equals("palFactTxt")) {
      textField.add(new AttributeModifier("tabindex", (item.getIndex() + 1) + ""))
    } else if (markupid.equals("promotionTxt")) {
      textField.add(new AttributeModifier("tabindex", (item.getIndex() + 2) + ""))
    } else if (markupid.equals("infoTxt")) {
      textField.add(new AttributeModifier("tabindex", (item.getIndex() + 3) + ""))
    }

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
       
      } //end of onUpdate
    })
    textField
  } //end of textField
  
  //panel
  mainwmc.add(proListPager)
  proListPager.getPageable().setCurrentPage(setProjectArtPage)

  /** To set page number based on selected project */
  def setProjectArtPage(): Int = {
    val index = masterList.indexOf(setSelectedAVBPage()) + 1
    currArtListPage = index > pageSize match {
      case true => if (index % pageSize == 0) (index / pageSize) - 1 else (index / pageSize)
      case false => 0
    }
    currArtListPage
  }

  def setSelectedAVBPage(): ProjectArtEntity = {
    val selEnty = ms.selFLEnty
    if (selEnty != null && selEnty.artNo != 0 && selEnty.varNo != 0 && selEnty.gebiNo != 0) {
      val avgEnty = ArtVarGeb(selEnty.artNo, selEnty.varNo, selEnty.gebiNo)
      val optAVGRow = masterList.filter(_.avg == avgEnty).headOption
      optAVGRow match { case Some(x) => optAVGRow.get; case _ => masterList.head }
    } else masterList.head
  }

  def doInitialize = {
    (masterList.size > 0) match {
      case true => selectedRow = masterList.head 
      case _ => /* Nothing to do */
    }

  } //end of doInitialize
}//end of ProjectPanel.