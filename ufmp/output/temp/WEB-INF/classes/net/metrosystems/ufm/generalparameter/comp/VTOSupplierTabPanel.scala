package net.metrosystems.ufm.generalparameter.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ListBuffer, ListMap}
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.{AjaxEventBehavior, AjaxRequestTarget}
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import org.apache.wicket.model.{IModel, Model}
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.{TableClickSelectionBehavior, TableHighlightBehavior}
import net.metrosystems.base.web.component.{MSModalWindow, MSPagingNavigatorWithSizeControl}
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.{MSAjaxLink, MSIndicatingAjaxSortLink}
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.ufm.generalparameter.entity.{VTOSupplierEntity, VTOSupplierTabGlue}
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener
import scala.collection.mutable.{  HashMap }
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
object VTOSupplierTabPanel {
  def apply(id: String, isAdmin: Boolean, parent: GeneralParameter,loggedInUserId: String) = {
    new VTOSupplierTabPanel(id, isAdmin, parent,loggedInUserId)
  }
}

/** 
 * PAXDSupplierTabPanel Companion class, which holds all the components 
 * related to PAXDSupplier 
 */
@serializable
class VTOSupplierTabPanel(id: String, isAdmin: Boolean, parent: GeneralParameter,loggedInUserId: String) extends Panel(id) with ButtonAction {
  val vtoSuppGlue = new VTOSupplierTabGlue(loggedInUserId)
  val _masterList: ListBuffer[VTOSupplierEntity] = new ListBuffer()
  var tempLiBuf = new ListBuffer[VTOSupplierEntity]
  _masterList.appendAll(getEntityData)
  log.debug("Initial data is loaded successfully")
  
  var selectedPaxdSuppVO:VTOSupplierEntity = _
  var addVTOSuppEntity:VTOSupplierEntity = VTOSupplierEntity(None, Some(""),Some(""),Some(""))
  var canEditPaxdSupp:VTOSupplierEntity = VTOSupplierEntity(None, Some(""),Some(""),Some(""))
  var sortOrder = false 
  var pageSize = 6
  var liDel = new ListBuffer[Int]()
  var newVTOSuppNo = ""
  var newVTOSupName = ""
  var newTradtype= ""
  var newFileType= ""
  var newWebserviceCheck:Boolean=_ 
 
  val vtoSuppForm = new Form("VTOSuppTabForm")
  this add (vtoSuppForm)
  vtoSuppForm.setOutputMarkupId(true)
  
  /* Add the model window */
  val modal: MSModalWindow= new MSModalWindow("modal")
  vtoSuppForm add modal

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  vtoSuppForm.add(mainwmc)

  /* Create table header List */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("VTOSuppNoLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("VTOSuppNameLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("DelButtonLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("webserviceLink",linkMap,classOf[Boolean])
  
  /* To handle ajax links click operation */
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        tempLiBuf.clear(); tempLiBuf.appendAll(_masterList)
        _masterList.clear      
        var sortingAlg = this.getId() match {
          case ("VTOSuppNoLink") if ascendingSort => (a1: VTOSupplierEntity, a2: VTOSupplierEntity) => a1.supplierNo < a2.supplierNo          
          case ("VTOSuppNoLink") => (a1: VTOSupplierEntity, a2: VTOSupplierEntity) => a1.supplierNo > a2.supplierNo          
          case ("VTOSuppNameLink") if ascendingSort => (a1: VTOSupplierEntity, a2: VTOSupplierEntity) =>  a1.supplierName < a2.supplierName          
          case ("VTOSuppNameLink") => (a1: VTOSupplierEntity, a2: VTOSupplierEntity) => a1.supplierName > a2.supplierName
          case("webserviceLink")if ascendingSort=>(a1:VTOSupplierEntity,a2:VTOSupplierEntity)=> a1.webserviceCheck.compareTo(a2.webserviceCheck) < 0
          case("webserviceLink")=>(a1:VTOSupplierEntity,a2:VTOSupplierEntity)=>a1.webserviceCheck.compareTo(a2.webserviceCheck) > 0
          
          case _  => (a1: VTOSupplierEntity, a2: VTOSupplierEntity) => true                        
        }//end of match     
      
        ascendingSort = !ascendingSort
        _masterList.appendAll(tempLiBuf.sortWith(sortingAlg)) 
        target.add(mainwmc)
      }//end of onClick
    }//end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  }//end of createIndicatingAjaxLink

  /* Data provider for the table */
  var ldv = new ListDataProvider[VTOSupplierEntity](_masterList)
  /* Data view for the table */
  
  var paxdSuppDataView = prepareDataView(ldv)

  mainwmc.add(paxdSuppDataView)
  /* To handle the page navigation for the table */
  mainwmc.add(new MSPagingNavigatorWithSizeControl("pager", paxdSuppDataView, null, true, null, null, null,this.getClass.getSimpleName)) 
  mainwmc.add(new TableClickSelectionBehavior("#vtosupptable"))
  mainwmc.add(new TableHighlightBehavior("#vtosupptable"))
  
  var selectedItemNo = 0
  def getSelectedItemNo() = selectedItemNo  
  
  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareDataView(ldv:ListDataProvider[VTOSupplierEntity]): DataView[VTOSupplierEntity] = {
    var paxdSuppDataView = new DataView[VTOSupplierEntity]("VTOSupplierTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[VTOSupplierEntity]) {
          //#W6S
        val wmc = new RowWMC("wmc", item)
//        val wmc = new RowWMC("wmc", item, (target: AjaxRequestTarget, item: Item[PAXDSupplierEntity]) => {}, getSelectedItemNo)
        //#W6E
        val vtoSupplierVO = item.getModelObject()
        item add wmc
        val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => {
          /* Do Nothing */
        }
        
        /* To capture the selected row/object in the data view */       
        item.add(new AjaxEventBehavior("onclick") {
          def onEvent(target: AjaxRequestTarget) {                    
            setSelectedObject(item.getModelObject)
          }                  
        })        
        
        /* Wicket binding and column binding value object */
        var lblVTOSuppNo = getMSLabel("VTOSuppNo",  VarModel(vtoSupplierVO.supplierNo), vtoSupplierVO)
          var lblVTOSuppName = getMSLabel("VTOSuppName", VarModel(vtoSupplierVO.supplierName), vtoSupplierVO)
          var lbVTOWebservice = MSAjaxCheckBox("webserviceCheck", VarModel(vtoSupplierVO.webserviceCheck, vtoSupplierVO.webserviceCheck_=),ajaxCheckBoxFunct){ MSCompSettings(()=>isAdmin, () => false)}
          wmc.add(lblVTOSuppNo.setVisible(linkMap.get("VTOSuppNoLink").get.isVisible))
          wmc.add(lblVTOSuppName.setVisible(linkMap.get("VTOSuppNameLink").get.isVisible))   
         wmc.add(lbVTOWebservice.setVisible(linkMap.get("webserviceLink").get.isVisible))
        wmc.add(renderImage("DelButton", item, isAdmin))
      }
    } //end of DataView
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=parent.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
    paxdSuppDataView setItemsPerPage(pageSize)
    paxdSuppDataView
  }//end of creating a DataView.
  
  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: VTOSupplierEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = (
        this.add(if (entity.isNewPaxdSupplier) getRedAttModifier() else getDefaultAttModifier()))
    }
    msLbl
  }//getMSLabel
  

  val btnAddVTOSuppOnClick = (target: AjaxRequestTarget) => {
        try { 
          parent.removeMsg(target)
          /* To show the selected puar in model dialog */         
          newVTOSuppNo = "" ;newVTOSupName="";newTradtype=""; newWebserviceCheck=true;
          addVTOSuppEntity._supplierNo = None  //To reset the supplier number          
          
          addVTOSuppEntity._supplierName = None  //To reset the supplier name          
          addVTOSuppEntity._tradingOffice= None
          
          val modalpanel = new CreateVTOSupplierPanel(modal.getContentId, modal, VTOSupplierTabPanel.this,parent)        
          modal.setContent(modalpanel)
          modal.setInitialWidth(700)
          modal.setInitialHeight(300)
          modal.setTitle(parent.getKeyVal("createNewVTOSupplierTitle"))
          
          /* To set the focus component */
          target.focusComponent(modalpanel.vtoSupplierTxt)
          
          /* To avoid the Warning "Do you want  to navigate away from this page */
          target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
          modal.show(target)          
        } catch { case e: Throwable => log.error("",e) }        
  }
  val btnAddVTOSupp = MSAjaxLink("AddVTOSupp", btnAddVTOSuppOnClick, mainwmc) 
//#W6E  
  /**
   * To add a new VTO Supplier, if it is valid
   */
  def addNewVTOSupplier(target: AjaxRequestTarget): Boolean = {
    var isAdded = false
    try {
      if( newVTOSuppNo !=null && !newVTOSuppNo.equals(""))addVTOSuppEntity.supplierNo_=(newVTOSuppNo.toInt)
      if( newVTOSupName !=null && !newVTOSupName.equals("")) addVTOSuppEntity.supplierName_=(newVTOSupName)
      if( newTradtype !=null && !newTradtype.equals("")) addVTOSuppEntity.tradingOffice_=(newTradtype)
      if(!newWebserviceCheck.equals("")) addVTOSuppEntity.webserviceCheck_=(newWebserviceCheck)
       if( newFileType !=null && !newFileType.equals("")) addVTOSuppEntity.fileidentifier_=(newFileType)
      if(  !vtoSuppGlue.isLogisticSupplier(addVTOSuppEntity)) {
            if(  vtoSuppGlue.isValidSupplier(addVTOSuppEntity)) { 
                if(isAlreadyExists(addVTOSuppEntity._supplierNo)) {
                  /* Show it in the feedback panel */
                  parent.showError("supplierAlreadyExists", target)
                } else {
                  addVTOSuppEntity.setChangeType(StateChangeType.ADD)
                  _masterList.prepend(deepCopy(addVTOSuppEntity))     
                  target.add(mainwmc)
                  isAdded = true
                  parent.btnPanel.setBtnEnabled(true, target)
                }         
          } else {
            /* Show it in the feedback panel */
            parent.showError("supplierNotExists", target)
          }
      }else  {
        /* Show it in the feedback panel */
        parent.showError("logisticSupplierNotAllowed", target)
      } 
    } catch {
      case e: Throwable => log.error("ADD VTO supplier failed, reason:" ,e)
    }
    
    isAdded
  }//end of doAddNewPAXDSupplier
              
  /**
   * To set the selected value object to the global object.
   */  
  def setSelectedObject(selVO:VTOSupplierEntity) = selectedPaxdSuppVO = selVO
      
  /**
   * To add the button (delete) to the DataView component column. 
   */
  def renderImage(markupid: String, item: Item[VTOSupplierEntity], canEnabled: Boolean): MSAjaxLink[_] = {

    val onClickFunc = (target: AjaxRequestTarget) => {
        try {
          liDel.append(item.getModelObject.supplierNo)        
          _masterList.-=(item.getModelObject)                         
          target.add(mainwmc)
      } finally { 
        parent.buttonPanel.setBtnEnabled(true, target) 
          }
    }
    
    val ajButton = MSAjaxLink(markupid, onClickFunc) (
       MSAjaxSettings(ConfirmationListener(parent, "deleteConfirmation"), MSCompSettings(() => true, () => canEnabled)))
//    ajButton.ajaxSettings.aclList.+:(ConfirmationBehavior(parent, "deleteConfirmation"))
    ajButton
  }//end of renderImage 

  /**
   * Method to respond for button panel save.
   */
  override def onSaveClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in VTOSupp Pram class")
    var sb = new StringBuffer
    try {
      //log.debug("Master List" + _masterList)
      sb = vtoSuppGlue.doSync(_masterList, liDel)
      if (sb.length() > 0)  parent.showErrorMsg(  parent.getKeyValue("delVTOSuppNotPossible", HashMap("suppNums" -> sb.deleteCharAt(sb.length() - 1).toString()    )), target)
      else {parent.showInfo("saveVTOSuppParamsSuccess", target);parent.btnPanel.setBtnEnabled(false, target)}
      
    } catch {
      case e: Throwable => {
        log.error("Save VTO supplier parameters failed, reason:" ,e)
        parent.showErrorMsg(parent.getKeyVal("saveVTOSuppParamsFailed") + ":" + e.getMessage(), target)          
      }
    }

    try {
      if(sb.length <= 0) {
        /* Reload the values from the data base, and refresh the target
         * by giving the main container */ 
        _masterList.clear()
        _masterList.appendAll(getEntityData)  
        target.add(mainwmc)
      } else {
        //show it in the feedback panel to give a provision to the user to correct it.
      }
    } catch {
      case e: Throwable => log.error("Save VTO supplier, re-sync with DB is failed, reason:",e)
    }//end of try     
  }//end of save click
  
  /**
   * Method to respond for button panel cancel.
   */
  override def onCancelClick(target: AjaxRequestTarget) { 
    log.debug("Button click is triggered in VTOSupp Pram class") 
    /* Reload the values from the data base, and refresh the target
     * by giving the main container */ 
    try {
      _masterList.clear()
      _masterList.appendAll(getEntityData)  
      liDel.clear()
      target.add(mainwmc)
      parent.showInfo("reloadVTOSuppParamsSuccess", target)
      parent.btnPanel.setBtnEnabled(false, target)
    } catch {
      case e: Throwable => {
        log.error("Re-sync VTO supplier with DB is failed, reason:" ,e)
        parent.showErrorMsg(parent.getKeyVal("reloadPAXDSuppParamsFailed") + ":" + e.getMessage(), target)  
      }
    }//end of try     
  }//end of cancel click.
  
  /** Set initial component status */
  if(isAdmin)setEnableComponents(true)
  else setEnableComponents(false)

  /** 
   * Enable/Disable the components of steeringParamTabPanel components based on 
   * edit check box selection
   */
  def setEnableComponents(isEnable: Boolean): Unit = {
    btnAddVTOSupp setEnabled isEnable    
  }//end of setEnableComponents
  
  /*
   * To know whether the given supplier is already exists or not.
   */
  def isAlreadyExists(suppNo: Option[Int]):Boolean = {
    var isExists = false
    if(suppNo != None) {
      _masterList.foreach(ele => {
      if(ele._supplierNo.get == suppNo.get) isExists = true })
    }
    isExists
  }//end of existence check.

  /**
   * To get the test data, list of PAXDSupplierEntity
   */
 def getEntityData: List[VTOSupplierEntity] = {   
    vtoSuppGlue.loadAll()
    
  }

  /**
   * To Add/Delete the given list of VTO supplier given state change type
   */
  def isChanged(liPaxdSup: ListBuffer[VTOSupplierEntity], liDelIDs: ListBuffer[Int]): Boolean = {
    var result = false

    (liDelIDs.size > 0) match {
      case true => result = true
      case false => {
        for (vtoSup <- liPaxdSup) {
          val changeType: StateChangeType.Value = vtoSup.getChangeType

          /* do sync parent/puar entity */
          changeType match {
            case StateChangeType.ADD => result = true
            case _ => /* Nothing to do */
          } //end of match case                
        } //end of parent loop  
      }
    }

    result
  }//end of isChanged.  
  
  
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
  
  /** To get the deep copy of a given object */
  def deepCopy[A](a: A)(implicit m: reflect.Manifest[A]): A = util.Marshal.load[A](util.Marshal.dump(a))
  
 /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(vtoSuppForm , "onblur");
  
}