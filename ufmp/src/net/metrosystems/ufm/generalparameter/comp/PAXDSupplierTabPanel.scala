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
import net.metrosystems.ufm.generalparameter.entity.{PAXDSupplierEntity, PAXDSupplierTabGlue}
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener

object PAXDSupplierTabPanel {
  def apply(id: String, isAdmin: Boolean, parent: GeneralParameter) = {
    new PAXDSupplierTabPanel(id, isAdmin, parent)
  }
}

/** 
 * PAXDSupplierTabPanel Companion class, which holds all the components 
 * related to PAXDSupplier 
 */
@serializable
class PAXDSupplierTabPanel(id: String, isAdmin: Boolean, parent: GeneralParameter) extends Panel(id) with ButtonAction {
	val paxdSuppGlue = new PAXDSupplierTabGlue()
	val _masterList: ListBuffer[PAXDSupplierEntity] = new ListBuffer()
	var tempLiBuf = new ListBuffer[PAXDSupplierEntity]
  _masterList.appendAll(getEntityData)
  log.debug("Initial data is loaded successfully")
  
  var selectedPaxdSuppVO:PAXDSupplierEntity = _
  var addPaxdSuppEntity:PAXDSupplierEntity = PAXDSupplierEntity(None, Some(""))
	var canEditPaxdSupp:PAXDSupplierEntity = PAXDSupplierEntity(None, Some(""))
  var sortOrder = false 
  var pageSize = 6
  var liDel = new ListBuffer[Int]()
  var newPaxdSupp = ""
 
  val paxdSuppForm = new Form("PAXDSuppTabForm")
  this add (paxdSuppForm)
  paxdSuppForm.setOutputMarkupId(true)
  
  /* Add the model window */
  val modal: MSModalWindow= new MSModalWindow("modal")
  paxdSuppForm add modal

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  paxdSuppForm.add(mainwmc)

  /* Create table header List */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("PaxdSuppNoLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("PaxdSuppNameLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("DelButtonLink", linkMap, classOf[Int])
  
  /* To handle ajax links click operation */
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
  	var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
      	tempLiBuf.clear(); tempLiBuf.appendAll(_masterList)
      	_masterList.clear      
	      var sortingAlg = this.getId() match {
	        case ("PaxdSuppNoLink") if ascendingSort => (a1: PAXDSupplierEntity, a2: PAXDSupplierEntity) => a1.supplierNo < a2.supplierNo          
	        case ("PaxdSuppNoLink") => (a1: PAXDSupplierEntity, a2: PAXDSupplierEntity) => a1.supplierNo > a2.supplierNo          
	        case ("PaxdSuppNameLink") if ascendingSort => (a1: PAXDSupplierEntity, a2: PAXDSupplierEntity) =>  a1.supplierName < a2.supplierName          
	        case ("PaxdSuppNameLink") => (a1: PAXDSupplierEntity, a2: PAXDSupplierEntity) => a1.supplierName > a2.supplierName
	        case _  => (a1: PAXDSupplierEntity, a2: PAXDSupplierEntity) => true                        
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
  var ldv = new ListDataProvider[PAXDSupplierEntity](_masterList)
  /* Data view for the table */
  
  var paxdSuppDataView = prepareDataView(ldv)

  mainwmc.add(paxdSuppDataView)
  /* To handle the page navigation for the table */
  mainwmc.add(new MSPagingNavigatorWithSizeControl("pager", paxdSuppDataView, null, true, null, null, null,this.getClass.getSimpleName)) 
  mainwmc.add(new TableClickSelectionBehavior("#paxdsupptable"))
  mainwmc.add(new TableHighlightBehavior("#paxdsupptable"))
  
  var selectedItemNo = 0
  def getSelectedItemNo() = selectedItemNo  
  
  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareDataView(ldv:ListDataProvider[PAXDSupplierEntity]): DataView[PAXDSupplierEntity] = {
	  var paxdSuppDataView = new DataView[PAXDSupplierEntity]("PAXDSupplierTable", ldv) {
		  val serialVersionUID = 1L

		  @Override
		  def populateItem(item: Item[PAXDSupplierEntity]) {
		      //#W6S
			  val wmc = new RowWMC("wmc", item)
//			  val wmc = new RowWMC("wmc", item, (target: AjaxRequestTarget, item: Item[PAXDSupplierEntity]) => {}, getSelectedItemNo)
			  //#W6E
			  val paxdSupplierVO = item.getModelObject()

			  item add wmc
			  
			  /* To capture the selected row/object in the data view */			  
			  item.add(new AjaxEventBehavior("onclick") {
				  def onEvent(target: AjaxRequestTarget) {										
				  	setSelectedObject(item.getModelObject)
				  }				  				 
			  })			  
			  
			  /* Wicket binding and column binding value object */
			  var lblPaxdSuppNo = getMSLabel("PaxdSuppNo",  VarModel(paxdSupplierVO.supplierNo), paxdSupplierVO)
		      var lblPaxdSuppName = getMSLabel("PaxdSuppName", VarModel(paxdSupplierVO.supplierName), paxdSupplierVO)		      
		      wmc.add(lblPaxdSuppNo.setVisible(linkMap.get("PaxdSuppNoLink").get.isVisible))
		      wmc.add(lblPaxdSuppName.setVisible(linkMap.get("PaxdSuppNameLink").get.isVisible))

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
  def getMSLabel[T](wid: String, model: IModel[T], entity: PAXDSupplierEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = (
        this.add(if (entity.isNewPaxdSupplier) getRedAttModifier() else getDefaultAttModifier()))
    }
    msLbl
  }//getMSLabel
  
  /**
   * To add the new PAXD Supplier to the data view.
   */
//#W6S  
//  var btnAddPAXDSupp = new MSAjaxLink("AddPAXDSupp") {
//  	private val serialVersionUID: Long  = 1L	  
//  		def onClick(target: AjaxRequestTarget) = {		  	
//		  	/* To open a model dialog */
//				try {	
//					parent.removeMsg(target)
//					/* To show the selected puar in model dialog */					
//					newPaxdSupp = ""
//					addPaxdSuppEntity._supplierNo = None  //To reset the supplier number					
//					val modalpanel = new CreatePAXDSupplierPanel(modal.getContentId, modal, PAXDSupplierTabPanel.this)				
//					modal.setContent(modalpanel)
//					modal.setInitialWidth(400)
//					modal.setInitialHeight(200)
//					modal.setTitle(parent.getKeyVal("createNewPAXDSupplierTitle"))
//					
//					/* To set the focus component */
//					target.focusComponent(modalpanel.paxdSupplier)
//					
//					/* To avoid the Warning "Do you want to navigate away from this page */
//					target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
//					modal.show(target)					
//				} catch { case e: Throwable => log.error("",e)}				
//		  }//end of onClick
//  	
//  		def onError(target: AjaxRequestTarget) = {}
//  };
//  mainwmc add btnAddPAXDSupp
  val btnAddPAXDSuppOnClick = (target: AjaxRequestTarget) => {
				try {	
					parent.removeMsg(target)
					/* To show the selected puar in model dialog */					
					newPaxdSupp = ""
					addPaxdSuppEntity._supplierNo = None  //To reset the supplier number					
					val modalpanel = new CreatePAXDSupplierPanel(modal.getContentId, modal, PAXDSupplierTabPanel.this)				
					modal.setContent(modalpanel)
					modal.setInitialWidth(400)
					modal.setInitialHeight(200)
					modal.setTitle(parent.getKeyVal("createNewPAXDSupplierTitle"))
					
					/* To set the focus component */
					target.focusComponent(modalpanel.paxdSupplier)
					
					/* To avoid the Warning "Do you want to navigate away from this page */
					target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
					modal.show(target)					
				} catch { case e: Throwable => log.error("",e) }				
  }
  val btnAddPAXDSupp = MSAjaxLink("AddPAXDSupp", btnAddPAXDSuppOnClick, mainwmc) 
//#W6E  
  /**
   * To add a new PAXD Supplier, if it is valid
   */
  def addNewPAXDSupplier(target: AjaxRequestTarget): Boolean = {
  	var isAdded = false
  	try {
  		addPaxdSuppEntity.supplierNo_=(newPaxdSupp.toInt)
	  	if(paxdSuppGlue.isValidSupplier(addPaxdSuppEntity)) { 
	  		if(isAlreadyExists(addPaxdSuppEntity._supplierNo)) {
	  			/* Show it in the feedback panel */
	  			parent.showError("supplierAlreadyExists", target)
	  		} else {
	  			addPaxdSuppEntity.setChangeType(StateChangeType.ADD)
	  			_masterList.prepend(deepCopy(addPaxdSuppEntity))     
	  			target.add(mainwmc)
	  			isAdded = true
	  			parent.btnPanel.setBtnEnabled(true, target)
	  		}		  		
	  	} else {
	  		/* Show it in the feedback panel */
	  		parent.showError("supplierNotExists", target)
	  	}	  	
  	} catch {
  		case e: Throwable => log.error("ADD PAXD supplier failed, reason:" ,e)
  	}
  	
  	isAdded
  }//end of doAddNewPAXDSupplier
            	
  /**
   * To set the selected value object to the global object.
   */  
  def setSelectedObject(selVO:PAXDSupplierEntity) = selectedPaxdSuppVO = selVO
      
  /**
   * To add the button (delete) to the DataView component column. 
   */
  def renderImage(markupid: String, item: Item[PAXDSupplierEntity], canEnabled: Boolean): MSAjaxLink[_] = {

//W6S
//  	val ajButton = new MSAjaxLink(markupid) {		
//  		def onClick(target:AjaxRequestTarget): Unit = {
//  			try {
//					liDel.append(item.getModelObject.supplierNo)				
//					_masterList.-=(item.getModelObject)			       			        
//					target.add(mainwmc)
//  			} finally { parent.buttonPanel.setBtnEnabled(true, target) }						 
//  		}//end of onSubmit
//  		def onError(target: AjaxRequestTarget) = {}
//
//      /* To get the confirmation dialog before delete the record */
//      override def getAjaxCallDecorator(): IAjaxCallDecorator = {
//        new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
//          override def preDecorateScript(script: CharSequence): CharSequence = {
//            var conMsg = parent.getKeyVal("deleteConfirmation")
//            "if(!confirm('" + conMsg + "')) return false;" + script;
//          }
//        };
//      }//end of getAjaxCallDecorator  		
//  	};
//  	
//  	ajButton setEnabled canEnabled
//  	ajButton
//W6E
  	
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
  	log.debug("Button click is triggered in PAXDSupp Pram class")
  	var sb = new StringBuffer
  	try {
  		//log.debug("Master List" + _masterList)
  		sb = paxdSuppGlue.doSync(_masterList, liDel)
  		parent.showInfo("savePAXDSuppParamsSuccess", target)
  		parent.btnPanel.setBtnEnabled(false, target)
  	} catch {
	  	case e: Throwable => {
	  		log.error("Save PAXD supplier parameters failed, reason:" ,e)
	  		parent.showErrorMsg(parent.getKeyVal("savePAXDSuppParamsFailed") + ":" + e.getMessage(), target)					
	  	}
  	}

  	try {
  		if(sb.length <= 0) {
  			/* Reload the values from the data base, and refresh the target
  			 * by giving the main container */ 
  			_masterList.clear()
  			_masterList.appendAll(getEntityData)	
  			liDel.clear()
  			target.add(mainwmc)
  		} else {
  			//show it in the feedback panel to give a provision to the user to correct it.
  		}
  	} catch {
  		case e: Throwable => log.error("Save PAXD supplier, re-sync with DB is failed, reason:" ,e)
  	}//end of try		  
  }//end of save click
  
  /**
	 * Method to respond for button panel cancel.
	 */
  override def onCancelClick(target: AjaxRequestTarget) {	
  	log.debug("Button click is triggered in PAXDSupp Pram class")	
  	/* Reload the values from the data base, and refresh the target
  	 * by giving the main container */ 
  	try {
  		_masterList.clear()
  		_masterList.appendAll(getEntityData)	
  		liDel.clear()
  		target.add(mainwmc)
  		parent.showInfo("reloadPAXDSuppParamsSuccess", target)
  		parent.btnPanel.setBtnEnabled(false, target)
  	} catch {
	  	case e: Throwable => {
	  		log.error("Re-sync PAXD supplier with DB is failed, reason:" ,e)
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
		btnAddPAXDSupp setEnabled isEnable		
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
  def getEntityData: List[PAXDSupplierEntity] = { 	
  	paxdSuppGlue.loadAll()
  }

  /**
   * To Add/Delete the given list of PAXD supplier given state change type
   */
  def isChanged(liPaxdSup: ListBuffer[PAXDSupplierEntity], liDelIDs: ListBuffer[Int]): Boolean = {
    var result = false

    (liDelIDs.size > 0) match {
      case true => result = true
      case false => {
        for (paxdSup <- liPaxdSup) {
          val changeType: StateChangeType.Value = paxdSup.getChangeType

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
  AjaxFormValidatingBehavior.addToAllFormComponents(paxdSuppForm , "onblur");
}