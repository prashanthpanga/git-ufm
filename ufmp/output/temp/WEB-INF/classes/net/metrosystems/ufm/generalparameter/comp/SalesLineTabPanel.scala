package net.metrosystems.ufm.generalparameter.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.model.IModel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxSortLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.ufm.generalparameter.entity.SalesLineEntity
import net.metrosystems.ufm.generalparameter.entity.SalesLineTabGlue
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.RootApp

object SalesLineTabPanel {
  def apply(id: String, isAdmin: Boolean, parent: GeneralParameter) = {
    new SalesLineTabPanel(id, isAdmin, parent)
  }
}

/**
 * SalesLineTabPanel Companion class, which holds all the components
 * related to SalesLine parameters.
 */
@serializable
class SalesLineTabPanel(id: String, isAdmin: Boolean, parent: GeneralParameter) extends Panel(id) with ButtonAction {
  val validate = new Validate(parent)
  val slGlue = new SalesLineTabGlue()
  val _masterList: ListBuffer[SalesLineEntity] = new ListBuffer()
  var tempLiBuf = new ListBuffer[SalesLineEntity]
  _masterList.appendAll(getEntityData.sortBy(_.sl_id))
  log.debug("Initial data is loaded successfully")

  var lbActiveSLIds = getSelectedSLs(_masterList)

  var selectedSLEntity: SalesLineEntity = _
  var sortOrder = false
  var slVOEditModel: SalesLineEntity = SalesLineEntity(-1, -1, false, false, None, false)

  val salesLineForm = new Form("SalesLineTabForm")
  this add (salesLineForm)
  salesLineForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  salesLineForm.add(mainwmc)

  /* Add the model window */
  val modal: MSModalWindow = new MSModalWindow("modal")
  salesLineForm add modal

  /* Create table header List */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("IDLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("ActiveLink", linkMap, classOf[Boolean])
  mainwmc add createIndicatingAjaxLink("IsMGLSalesLineLink", linkMap, classOf[Boolean])
  mainwmc add createIndicatingAjaxLink("PseudoStoreLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("SuperSlIdLink", linkMap, classOf[Int])

  /* To handle ajax links click operation*/
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        tempLiBuf.clear(); tempLiBuf.appendAll(_masterList)
        _masterList.clear
        var sortingAlg = this.getId() match {
          case ("IDLink") if ascendingSort => (a1: SalesLineEntity, a2: SalesLineEntity) => if (a1.id < a2.id) true else false
          case ("IDLink") => (a1: SalesLineEntity, a2: SalesLineEntity) => if (a1.id > a2.id) true else false
          case ("ActiveLink") if ascendingSort => (a1: SalesLineEntity, a2: SalesLineEntity) => a1.isActive.compareTo(a2.isActive) < 0
          case ("ActiveLink") => (a1: SalesLineEntity, a2: SalesLineEntity) => a1.isActive.compareTo(a2.isActive) > 0

          case ("IsMGLSalesLineLink") if ascendingSort => (a1: SalesLineEntity, a2: SalesLineEntity) => a1.isMGLSalesLine.compareTo(a2.isMGLSalesLine) < 0
          case ("IsMGLSalesLineLink") => (a1: SalesLineEntity, a2: SalesLineEntity) => a1.isMGLSalesLine.compareTo(a2.isMGLSalesLine) > 0

          case ("PseudoStoreLink") if ascendingSort => (a1: SalesLineEntity, a2: SalesLineEntity) => {
            (a1.pseudoStore.asInstanceOf[Option[Int]].getOrElse(0) < a2.pseudoStore.asInstanceOf[Option[Int]].getOrElse(0))
          }
          case ("PseudoStoreLink") => (a1: SalesLineEntity, a2: SalesLineEntity) => {
            (a1.pseudoStore.asInstanceOf[Option[Int]].getOrElse(0) > a2.pseudoStore.asInstanceOf[Option[Int]].getOrElse(0))
          }
          case ("SuperSlIdLink") if ascendingSort => (a1: SalesLineEntity, a2: SalesLineEntity) => if (a1.superSLID < a2.superSLID) true else false
          case ("SuperSlIdLink") => (a1: SalesLineEntity, a2: SalesLineEntity) => if (a1.superSLID > a2.superSLID) true else false
        } //end of match	    

        ascendingSort = !ascendingSort
        _masterList.appendAll(tempLiBuf.sortWith(sortingAlg))
        target.add(mainwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Data provider for the table */
  var ldv = new ListDataProvider[SalesLineEntity](_masterList)

  /* Data view for the table */
  var paxdSuppDataView = prepareDataView(ldv)
  mainwmc.add(paxdSuppDataView)
  mainwmc.add(new TableClickSelectionBehavior("#saleslines"))
  mainwmc.add(new TableHighlightBehavior("#saleslines"))

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareDataView(ldv: ListDataProvider[SalesLineEntity]): DataView[SalesLineEntity] = {
    var paxdSuppDataView = new DataView[SalesLineEntity]("SalesLineTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[SalesLineEntity]) {
        val wmc = new RowWMC("wmc", item)
        val slEntity = item.getModelObject()

        item add wmc

        /* To capture the selected row/object in the data view 		  
			  item.add(new AjaxEventBehavior("onclick") {
				  def onEvent(target: AjaxRequestTarget) {										
					setSelectedObject(item.getModelObject)
				  }				  				 
			  })*/

        /* Wicket binding and column binding value object */
        wmc.add(new MSLabel("ID", VarModel(slEntity.id)).setVisible(linkMap.get("IDLink").get.isVisible))

        val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => {
          parent.buttonPanel.setBtnEnabled(true, target)
        }

        var cbActive = MSAjaxCheckBox("Active", VarModel(slEntity.isActive, slEntity.isActive_=),
          ajaxCheckBoxFunct, wmc)
        var cbMGLSL = MSAjaxCheckBox("IsMGLSalesLine", VarModel(slEntity.isMGLSalesLine, slEntity.isMGLSalesLine_=),
          ajaxCheckBoxFunct, wmc){ MSCompSettings(()=>isAdmin)}

        var pstModel = VarModel(slEntity.pseudoStore, slEntity.pseudoStore_=, (s: String) => Option(s.toInt))
        var pseudoSt = createTextField("PseudoStore", pstModel)
        pseudoSt.setVisible(linkMap.get("PseudoStoreLink").get.isVisible)

        /* Only admin can edit the values */
        pseudoSt.setEnabled(isAdmin && (slEntity.pseudoStore != None && slEntity.pseudoStore.get != -1 && slEntity.pseudoStore.get != 0 ))

        /* @tobedone this should be handled in onConfigure method of component/text field */
        pseudoSt.setVisibilityAllowed(slEntity.pseudoStore != None && slEntity.pseudoStore.get != -1 && slEntity.pseudoStore.get != 0)

        wmc.add(pseudoSt)

        wmc.add(new MSLabel("SuperSLId", VarModel(if (slEntity.superSLID != 0) slEntity.superSLID else "")).setVisible(linkMap.get("SuperSlIdLink").get.isVisible))

        MSAjaxLink("DelButton", doDeleteSubSLFunc(slEntity), doErrorFunc, wmc)(MSCompSettings(() => slEntity.isSubSalesLine, () => true))
      } //end of populateItem
    } //end of DataView

    paxdSuppDataView
  } //end of creating a DataView. 

  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  def doAddSubSLFunc = (target: AjaxRequestTarget) => {
    try {
      parent.removeMsg(target)
      val slListToAdd = slGlue.getPrefferedSLsToAdd
      val modalpanel = new SalesLineAddPanel(modal.getContentId, slListToAdd, this)
      modal.setContent(modalpanel)
      modal.setInitialWidth(700)
      modal.setInitialHeight(270)
      modal.setTitle(parent.getKeyVal("addSubSLTitle"))
      if(slListToAdd.isEmpty) parent.showInfoMsg(parent.getKeyVal("NoPreferredSLFoundToAdd"),target)

      /* To avoid the Warning "Do you want to navigate away from this page */
      target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
      modal.show(target)
    } catch { case e: Throwable => log.error( "",e) }
  }

  def doDeleteSubSLFunc(slEntity: SalesLineEntity) = (target: AjaxRequestTarget) => {
    try {
      if (slEntity != null) {
        log.info("Deletion of sub sales line operation triggred for SL :" + slEntity.id)
        val result = parent.slGlue.deleteSubSL(slEntity)
        if (result == 1) {
          _masterList.clear()
          _masterList.appendAll(getEntityData().sortBy(_.sl_id))
          target.add(mainwmc)
          parent.showInfoMsg(parent.getKeyVal("slDeletedSuccessfully"), target)
        }
      }
    } catch {
      case e: Exception => {parent.showErrorMsg("Deletion of Sub Sales line operation is failed. ", target)
      log.error("Deletion of Sub Sales line operation is failed. " ,e)  
      }
    }
  }

  val btnAddVTOSupp = MSAjaxLink("AddSubSl", doAddSubSLFunc, mainwmc)

  /** This method creates an ajax enabled input field */
  def createTextField[T](markupid: String, model: IModel[T]): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, model);
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) { target.add(textField); }
    })

    /* To enable the buttons */
    textField.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
      def onUpdate(target: AjaxRequestTarget) {
        parent.buttonPanel.setBtnEnabled(true, target)
      }
    })

    textField
  } //end of createTextField

  /**
   * Method to respond for button panel save.
   */
  override def onSaveClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in SL tab Pram class")
    try {
      if (isValidSLs(_masterList, target)) {
        if (validateAndAsignHierarchyNumber(_masterList, target)) {
          if (validateSLDependentOS(_masterList, target)) {
            if (slGlue.save(_masterList)) {
              parent.showInfo("saveSLParamsSuccess", target)
              parent.btnPanel.setBtnEnabled(false, target)
            } else parent.showError("saveSLParamsFailed", target)
          }
        } //end of HierarchyNoCheck.
      }
    } catch {
      case e: Exception => {
        log.error("Save saleslines failed, reason:" ,e)
        parent.showErrorMsg(parent.getKeyVal("saveSLParamsFailed") + ":" + e.getMessage(), target)
      }
    }
  } //end of save click  

  /**
   * To validate all the SLs in the given list
   * otherwise the message will be send it to the feedback panel
   */
  def isValidSLs(liParam: ListBuffer[SalesLineEntity], target: AjaxRequestTarget): Boolean = {
    var sbCotCheck = new StringBuffer()
    var isValid = true
    try {
      sbCotCheck = validate.isValidSLDefinitions(liParam)
    } catch {
      case e: Throwable => {
        log.error("SL validation is failed dueto the following reason:" ,e)
        throw e
      }
    }

    /* Show it in feedback panel */
    if (sbCotCheck.length() > 0) {
      parent.showErrorMsg(sbCotCheck.toString(), target)
      isValid = false
    }

    isValid
  } //end of doValidate

  /**
   * Method to respond for button panel cancel.
   */
  override def onCancelClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in ST Pram class")
    try {
      _masterList.clear()
      _masterList.appendAll(getEntityData())
      target.add(mainwmc)
      parent.showInfo("reloadSLParamsSuccess", target)
      parent.btnPanel.setBtnEnabled(false, target)
    } catch {
      case e: Exception => {
        log.error("Restting saleslines failed, reason:" ,e)
        parent.showErrorMsg(parent.getKeyVal("reloadSLParamsFailed") + ":" + e.getMessage(), target)
      }
    }
  } //end of cancel click.

  /** Set initial component status */
  if (isAdmin) setEnableComponents(true)
  else setEnableComponents(false)

  /**
   * Enable/Disable the components based on edit check box selection
   */
  def setEnableComponents(isEnable: Boolean): Unit = {
    /* To set the edit value*/
    for (slVOItem <- _masterList) {
      slVOItem.canEdit = isEnable
    } //end of for.    	    	    	
  } //end of setEnableComponents

  /**
   * To set the selected value object to the global object.
   */
  def setSelectedObject(selEntity: SalesLineEntity) = selectedSLEntity = selEntity

  /**
   * To validate that the given pseudo store (blz) is having hierarchy number or not
   * if not it will give the error msg to the user and return false (to prevent save operation),
   * if yes it will assign the hierarchy to the entity object
   */
  def validateAndAsignHierarchyNumber(mstList: ListBuffer[SalesLineEntity], target: AjaxRequestTarget): Boolean = {
    var isValid = true
    try {
      for (slEntity <- mstList) {
        if (slEntity.pseudoStore != None) {
          var hierNo: Option[Int] = slGlue.findAvailablePseudoSTHierarchyNumber(slEntity.id, slEntity.pseudoStore)
          //Check if the sub SL have valid super sl pseduo store
          if (slEntity.isSubSalesLine && (hierNo == None || hierNo == null)) hierNo =slGlue.findAvailablePseudoSTHierarchyNumber(RootApp.vl, slEntity.pseudoStore)
          if (hierNo == None || hierNo == null) {
            val params = HashMap("store" -> (slEntity.pseudoStore.get + ""), "sl" -> (slEntity.id + ""))
            parent.showErrorMsg(parent.getKeyValue("notVlaidPseudoStore", params), target)
            log.info(parent.getKeyValue("notVlaidPseudoStore", params))
            isValid = false
          } else {
            slEntity.pseudoStHierNr = hierNo.get
          }
        } //end of null check.
      } //end of for.  	
    } catch {
      case e: Throwable => {
        isValid = false
        log.error("Finding of available pseudo store hierarchy number failed:" ,e)
      }
    } //end of try

    isValid
  } //end of isValidBlz

  /**
   * If any sl is deselected (de activated), if that sl_id is having dependent os, it will not allow to save
   */
  def validateSLDependentOS(mstList: ListBuffer[SalesLineEntity], target: AjaxRequestTarget): Boolean = {
    var isValid = true
    try {
      for (slEntity <- mstList) {
        if (isValid && !slEntity.isActive && lbActiveSLIds.contains(slEntity.sl_id)) {
          var noOfDependentOS = slGlue.getNoOfSLDependentOS(slEntity.sl_id)
          if (noOfDependentOS != -1 && noOfDependentOS > 0) {
            val params = HashMap("sl" -> (slEntity.id + ""), "count" -> (noOfDependentOS + ""))
            parent.showErrorMsg(parent.getKeyValue("slCannotbeDeSelected", params), target)
            log.info(parent.getKeyValue("slCannotbeDeSelected", params))
            isValid = false
          }
        } //end of null check.
      } //end of for.  	
    } catch {
      case e: Throwable => {
        isValid = false
        log.error("Finding the dependent OS count for a SL is failed" ,e)
      }
    } //end of try

    isValid
  } //end of isValidBlz 

  /**
   * To get the list of selected/Active SL ids.
   */
  def getSelectedSLs(lbParam: ListBuffer[SalesLineEntity]): ListBuffer[Integer] = {
    var lb = new ListBuffer[Integer]()
    var isActiveList = lbParam.groupBy(_.isActive)
    for ((isActive, eachList) <- isActiveList) {
      if (isActive) eachList.foreach(ele => lb.append(ele.sl_id))
    }
    lb
  }

  val mainScreen = parent

  /**
   * To get the entity data from the DB
   */
  def getEntityData(): List[SalesLineEntity] = {
    slGlue.loadSalesLineParams()
  } //end of getEntityData
}//end of class.