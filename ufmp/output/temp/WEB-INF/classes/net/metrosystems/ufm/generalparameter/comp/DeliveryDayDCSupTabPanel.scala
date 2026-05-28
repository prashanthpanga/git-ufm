package net.metrosystems.ufm.generalparameter.comp

import net.metrosystems.ufm.generalparameter.GeneralParameter
import org.apache.wicket.markup.html.panel.Panel
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.generalparameter.entity.DeliveryDayDCSupEntity
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.ufm.generalparameter.entity.DeliveryDayDcSupGlue
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.ajax.markup.html.AjaxLink
import scala.collection.mutable.ListMap
import net.metrosystems.base.web.component.link.MSIndicatingAjaxSortLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import com.itextpdf.text.PageSize
import scala.collection.JavaConversions.bufferAsJavaList
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.util.UFMUtils

object DeliveryDayDCSupTabPanel {
  def apply(id: String, isAdmin: Boolean, parent: GeneralParameter) = {
    new DeliveryDayDCSupTabPanel(id, isAdmin, parent)
  }
}

class DeliveryDayDCSupTabPanel(id: String, isAdmin: Boolean, parent: GeneralParameter) extends Panel(id) with ButtonAction  {
 
  val delDayDcGlue = new DeliveryDayDcSupGlue()
  val dcMD = RootApp.proxyMD.getDCInfoMap()
   val _masterList: ListBuffer[DeliveryDayDCSupEntity] = new ListBuffer()
  var deletedList = new ListBuffer[DeliveryDayDCSupEntity]
  _masterList.appendAll(getEntityData)
  var pageSize = 10
  val generalParameterTab = parent
  
  var newOrdDcNum = ""
  var newOrdDcName = ""
  var newDelDayDcNum= ""
  var newDelDayDcName= ""
  var newCommSuppNum= ""
  var newCommSuppName= ""
  
   var selectedOrderDC:DeliveryDayDCSupEntity = _
  var addDelDayDCSupEntity:DeliveryDayDCSupEntity = DeliveryDayDCSupEntity(None, Some(""),None,Some(""),None,Some(""))
  
  
  val delDayDcsupForm = new Form("DelDayDCTabForm")
  this add (delDayDcsupForm)
  delDayDcsupForm.setOutputMarkupId(true)
  
  
  val mainWebMarkupContainer = new WebMarkupContainer("mainwmc")
  mainWebMarkupContainer.setOutputMarkupId(true)
  delDayDcsupForm.add(mainWebMarkupContainer)
  
  
  /* Add the model window */
  val modal: MSModalWindow= new MSModalWindow("modal")
  delDayDcsupForm add modal
  
  
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable](); 
  mainWebMarkupContainer add createIndicatingAjaxLink("OrderDCNumberLink", linkMap, classOf[Int])
  mainWebMarkupContainer add createIndicatingAjaxLink("OrderDCNameLink", linkMap, classOf[String])
  mainWebMarkupContainer add createIndicatingAjaxLink("DeldayDCNumberLink", linkMap, classOf[Int])
  mainWebMarkupContainer add createIndicatingAjaxLink("DeldayDCNameLink", linkMap, classOf[String])
  mainWebMarkupContainer add createIndicatingAjaxLink("comsuppNumberLink", linkMap, classOf[Int])
  mainWebMarkupContainer add createIndicatingAjaxLink("comsuppNameLink", linkMap, classOf[String]) 
  mainWebMarkupContainer add createIndicatingAjaxLink("DCDeleteLink", linkMap, classOf[Int])
  
  var temporaryListBuffer = new ListBuffer[DeliveryDayDCSupEntity]
  
   /* To handle ajax links click operation */
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        temporaryListBuffer.clear(); temporaryListBuffer.appendAll(_masterList)
        _masterList.clear      
        var sortingAlg = this.getId() match {
          case ("OrderDCNumberLink") if ascendingSort => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) => a1.ordDcNumber < a2.ordDcNumber          
          case ("OrderDCNumberLink") => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) => a1.ordDcNumber > a2.ordDcNumber          
          case ("OrderDCNameLink") if ascendingSort => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) =>  a1.ordDcName < a2.ordDcName          
          case ("OrderDCNameLink") => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) => a1.ordDcName > a2.ordDcName
          case ("DeldayDCNumberLink") if ascendingSort => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) => a1.delDayDcNum < a2.delDayDcNum          
          case ("DeldayDCNumberLink") => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) => a1.delDayDcNum > a2.delDayDcNum          
          case ("DeldayDCNameLink") if ascendingSort => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) =>  a1.delDayDcName < a2.delDayDcName          
          case ("DeldayDCNameLink") => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) => a1.delDayDcName > a2.delDayDcName
          case ("comsuppNumberLink") if ascendingSort => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) => a1.comSuppNum < a2.comSuppNum          
          case ("comsuppNumberLink") => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) => a1.comSuppNum > a2.comSuppNum          
          case ("comsuppNameLink") if ascendingSort => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) =>  a1.comSuppName < a2.comSuppName          
          case ("comsuppNameLink") => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) => a1.comSuppName > a2.comSuppName
          
          case _  => (a1: DeliveryDayDCSupEntity, a2: DeliveryDayDCSupEntity) => true                        
        }//end of match     
      
        ascendingSort = !ascendingSort
        _masterList.appendAll(temporaryListBuffer.sortWith(sortingAlg)) 
        target.add(mainWebMarkupContainer)
      }//end of onClick
    }//end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  }//end of createIndicatingAjaxLink
  
  
  /* Data provider for the table */
  var ldv = new ListDataProvider[DeliveryDayDCSupEntity](_masterList)
  /* Data view for the table */
  
  var deldayDCDataView = prepareDataView(ldv)

  mainWebMarkupContainer.add(deldayDCDataView)
  /* To handle the page navigation for the table */
  mainWebMarkupContainer.add(new MSPagingNavigatorWithSizeControl("pager", deldayDCDataView, null, true, null, null, null,this.getClass.getSimpleName)) 
  mainWebMarkupContainer.add(new TableClickSelectionBehavior("#DeldayDctable"))
  mainWebMarkupContainer.add(new TableHighlightBehavior("#DeldayDctable"))
  
  
   /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareDataView(ldv: ListDataProvider[DeliveryDayDCSupEntity]): DataView[DeliveryDayDCSupEntity] = {
    var deldayDcDataView = new DataView[DeliveryDayDCSupEntity]("DelDayDCReportsTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[DeliveryDayDCSupEntity]) {
        val entity = item.getModelObject()
        val wmc = new RowWMC("wmc", item)

        item add wmc
        val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => {
          parent.buttonPanel.setBtnEnabled(true, target)
        }
        /* Wicket binding and column binding value object */
        wmc.add(new MSLabel("orddayDcNumber", VarModel(entity.ordDcNumber)).setVisible(true))
        wmc.add(new MSLabel("orddayDccName", VarModel(entity.ordDcName)).setVisible(true))
        
        wmc.add(new MSLabel("deldayDcNumber", VarModel(entity.delDayDcNum)).setVisible(true))
        wmc.add(new MSLabel("deldayDccName", VarModel(entity.delDayDcName)).setVisible(true))
        
        wmc.add(new MSLabel("comsuppNumber", VarModel(entity.comSuppNum)).setVisible(true))
        wmc.add(new MSLabel("comsuppName", VarModel(entity.comSuppName)).setVisible(true))
        
  
        wmc.add(renderDelImage("DelButton", item))
      }
    } //end of DataView
/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=parent.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
    deldayDcDataView setItemsPerPage (pageSize)
    deldayDcDataView
  } //end of creating a DataView.
  
 
  override def onSaveClick(target: AjaxRequestTarget) {
    try {
      /* If valid input/entity send it for save */
      var userId = parent.rtSession.userId
      if (userId.length() > 12) {
        userId = userId.substring(0, 12)
      }
      _masterList.appendAll(deletedList)
      val dcListToPersist = _masterList.filter(_.hasStateChanged)
      delDayDcGlue.doSync(dcListToPersist, userId)
      doRefresh(target)
      parent.showInfoMsg(parent.getKeyVal("saveorderDeliveryDayRecord") , target)
    } catch {
      case e: Throwable => {
        parent.showErrorMsg(parent.getKeyVal("saveorderDeliveryDayRecordFailed") + ":" + e.getMessage(), target)        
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

 
  
  
  /* Refreshing Data */
  def doRefresh(target: AjaxRequestTarget) {
    generalParameterTab.removeMsg(target)
    parent.btnPanel.setBtnEnabled(false, target)
    _masterList.clear()
    _masterList.appendAll(getEntityData)
    target add mainWebMarkupContainer
  }
  
  
    /**
   * To add the button (delete) to the DataView component column.
   */
  def renderDelImage(markupid: String, item: Item[DeliveryDayDCSupEntity]): MSAjaxLink[_] = {
    val deleteButtonOnClick = (target: AjaxRequestTarget) => {

        var deleted = true       
        val params = new HashMap[String, String]()
        params.put("ordDCId", item.getModelObject._ordDcNumber.get.toString)
        
        
          try {
            
              //val delElement = _masterList.find(_._ordDcNumber == item.getModelObject()._ordDcNumber)
            val delElement = item.getModelObject()
              // state for this will be used at sync time
              delElement.setChangeType(StateChangeType.DELETE)
              deletedList.+=(delElement)
              _masterList.-=(delElement)
              parent.btnPanel.setBtnEnabled(true, target)

          } catch {
            case t: Throwable => {
              deleted = false
              log.error("An error has occured while checking if a DC can be deleted: ", t)
              parent.showErrorMsg(parent.getKeyVal("masterData.generalParameter.dcTab.buttonPanel.save.error") + ":" + t.getMessage(), target)
            }
          }
        
        target.add(mainWebMarkupContainer)
      }
    val deleteButton = MSAjaxLink(markupid, deleteButtonOnClick)(MSAjaxSettings(ConfirmationListener(parent, "deleteConfirmation"),MSCompSettings(() => true, () => true)))    
    deleteButton
  }
  
  
var addDCsButton = MSAjaxLink("AddDC", (target: AjaxRequestTarget) => {
      /* To open a model dialog */
      try {
        addDelDayDCSupEntity._ordDcNumber= None 
        addDelDayDCSupEntity._ordDcName  = None 
        addDelDayDCSupEntity._delDayDcNum= None
        addDelDayDCSupEntity._delDayDcName= None
        addDelDayDCSupEntity._comSuppNum  = None
        addDelDayDCSupEntity._comSuppName = None
        parent.removeMsg(target)  
        val modalpanel = new DelDayDcSuppModalPanel(modal.getContentId, modal, DeliveryDayDCSupTabPanel.this, parent)
        modal.setContent(modalpanel)
        modal.setInitialWidth(550)
        modal.setInitialHeight(300)
        modal.setTitle(parent.getKeyVal("addDelDayDCsupplier"))

         /* To set the focus component */
          target.focusComponent(modalpanel.OrdDcNumberTextField)       

        /* To avoid the Warning "Do you want to navigate away from this page */
        target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
        modal.show(target)

      } catch {
        case e: Throwable => log.error("Dc add operation failed, due to: ",e)
      }
    } //end of onClick
  )
  mainWebMarkupContainer add addDCsButton
  
  
   /**
   * To add a new VTO Supplier, if it is valid
   */
  def addNewDC(target: AjaxRequestTarget):Boolean = {
    var isAdded = false
    try {
      if( newOrdDcNum !=null && !newOrdDcNum.equals(""))addDelDayDCSupEntity.ordDcNumber_(newOrdDcNum.toLong)
      if( newOrdDcName !=null && !newOrdDcName.equals("")) addDelDayDCSupEntity.ordDcName_(newOrdDcName)
      if( newDelDayDcNum !=null && !newDelDayDcNum.equals("")) addDelDayDCSupEntity.delDayDcNum_(newDelDayDcNum.toLong)
       if( newDelDayDcName !=null && !newDelDayDcName.equals("")) addDelDayDCSupEntity.delDayDcName_(newDelDayDcName)
       if( newCommSuppNum !=null && !newCommSuppNum.equals(""))addDelDayDCSupEntity.comSuppNum_(newCommSuppNum.toInt)
       if( newCommSuppName !=null && !newCommSuppName.equals(""))addDelDayDCSupEntity.comSuppName_(newCommSuppName)
       if(addDelDayDCSupEntity.ordDcNumber != addDelDayDCSupEntity.delDayDcNum){
       if(!delDayDcGlue.delDayRecordExits(addDelDayDCSupEntity)){         
         addDelDayDCSupEntity.setChangeType(StateChangeType.ADD)
         _masterList.prepend(UFMUtils.deepCopy(addDelDayDCSupEntity))
          temporaryListBuffer.clear();
         temporaryListBuffer.appendAll(_masterList)
        _masterList.clear
        _masterList.appendAll(temporaryListBuffer)
         target.add(mainWebMarkupContainer)
        isAdded = true
        parent.btnPanel.setBtnEnabled(true, target)
        resetParameters
       }else {
         var params = new HashMap[String, String]()
         params.put("orderDCNumber", addDelDayDCSupEntity.ordDcNumber.toString())
         params.put("deldayDCNumber", addDelDayDCSupEntity.delDayDcNum.toString())
         params.put("commSupplierNumber", addDelDayDCSupEntity.comSuppNum.toString())
          parent.showErrorMsg(parent.getKeyValue("deliverydayRecordExists", params), target)
          resetParameters
      }}else {
         var params = new HashMap[String, String]()
         params.put("orderDCNumber", addDelDayDCSupEntity.ordDcNumber.toString())
         params.put("deldayDCNumber", addDelDayDCSupEntity.delDayDcNum.toString())
        parent.showErrorMsg(parent.getKeyValue("orderDcAndDeliverdayMustNotBeSame", params), target)
      }
       
    } catch {
      case e: Throwable => log.error("ADD VTO supplier failed, reason:" ,e)
    }
    isAdded
}
  
  
 /**
   * To get the  list of dc data
   */
 def getEntityData: List[DeliveryDayDCSupEntity] = {   
    delDayDcGlue.loadAll()
    
  } 
 
 def resetParameters() = {

   newOrdDcNum = ""
   newOrdDcName = ""
   newDelDayDcNum= ""
   newDelDayDcName= ""
   newCommSuppNum= ""
   newCommSuppName= ""
  }
  

  
  
}