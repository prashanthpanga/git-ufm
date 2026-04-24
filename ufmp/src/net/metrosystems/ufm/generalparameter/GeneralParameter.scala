package net.metrosystems.ufm.generalparameter

import scala.annotation.serializable
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.mutable.{HashMap, ListBuffer}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.markup.html.tabs.{AbstractTab, ITab}
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.Model
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.{EmptyPanel, MSAjaxTabbedPanel}
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.generalparameter.comp.{GenParamButtonPanel, OrderReportsTabPanel, PAXDSupplierTabPanel, PurchaseAreaTabPanel, SalesLineTabPanel, SteeringParamTabPanel,VTOSupplierTabPanel,InterfacesTabPanel,RowSelectorTabPanel}
import net.metrosystems.ufm.generalparameter.entity.{PurchaseAreaTabGlue, SalesLineTabGlue, SteeringParamTabGlue,InterfacesTabGlue}
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.ufm.generalparameter.comp.DCSupplierTabPanel
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.generalparameter.comp.DeliveryDayDCSupTabPanel
import net.metrosystems.ufm.generalparameter.comp.SuppWhitelistTabPanel

@serializable
class GeneralParameter extends RootWebpage {		
	def  yellowPanel = new EmptyPanel("yellowPanel")
	def pageCaption: String = { getKeyVal("mainmenu_generalparameter") };
	def content(): String = {"General Parameters" };
	def buttonPanel = getButtonPanel
	val rtSession = getSession().asInstanceOf[RootSession]
	val stpGlue = new SteeringParamTabGlue()	
	val slGlue   = new SalesLineTabGlue()	
	val puarGlue = new PurchaseAreaTabGlue(getLoggedInUserID)	
	var selectedPanel:Panel = null
	// var selectedIndex = -1
	var btnPanel:GenParamButtonPanel = null
	var isHoldMDLSExpReq = if(RootApp.canHoldMDLSExp.equalsIgnoreCase("J")) true else false 
	
	/* To make the button panel call singleton */
	def getButtonPanel(): GenParamButtonPanel = {
		if(btnPanel == null) { btnPanel = new GenParamButtonPanel("buttonPanel", this) }
		btnPanel
	}
	
	var parentForm = new Form("form") {
		override protected def onSubmit(): Unit =  {
			log.debug("Onsubmit is called")
		}
	}// end of form
		
//	var tabbedPane = new AjaxTabbedPanel("gptabs", getTabs) {//getButtonPanel().btnSave.getMarkupId(), parentForm, feedbackPanel) {		
	var tabbedPane = new MSAjaxTabbedPanel("gptabs", getTabs, getButtonPanel().btnSave.getMarkupId(), 
			                                       parentForm, feedbackPanel, getKeyVal("tabChangeWithoutSaveMsg")) {		
	override def onAjaxUpdate(target: AjaxRequestTarget):Unit = {
	  	removeMsg(target)	  	
	  	buttonPanel.setBtnEnabled(false, target)
//		  var selectedTab:AbstractTab =  (getTabs.get(getSelectedTab())).asInstanceOf[AbstractTab];
//			//selectedIndex = getSelectedTab()			
		}		       	
	};	
	parentForm.add(tabbedPane)
	
	/**
	 * To get the list of tabs for TabbedPane
	 */
	def getTabs():List[ITab] = {	
		var tabList:List[ITab] = null
		try {
			val tab1: AbstractTab = (new AbstractTab(new Model(getKeyVal("steeringParameter"))) {
				override def getPanel(panelId: String) =  {					
					selectedPanel = SteeringParamTabPanel(panelId, getLoggedInUserID, isAdminUser, getGeneralParameter);
					selectedPanel					
					}}) 
			
			val tab2: AbstractTab = (new AbstractTab(new Model(getKeyVal("orderReports"))) {
				override def getPanel(panelId: String) =  {
					selectedPanel = OrderReportsTabPanel(panelId, isAdminUser, getGeneralParameter);
					selectedPanel
					}}) 
			
			val tab3: AbstractTab = (new AbstractTab(new Model(getKeyVal("purchaseArea"))) {
				override def getPanel(panelId: String) =  {				
					loadPUARTabInitialData										
					selectedPanel = PurchaseAreaTabPanel(panelId, getLoggedInUserID, isAdminUser, getGeneralParameter); 
					selectedPanel
					}}) 
			
			val tab4: AbstractTab = (new AbstractTab(new Model(getKeyVal("paxdSupplier"))) {
				override def getPanel(panelId: String) =  {
					selectedPanel = PAXDSupplierTabPanel(panelId, isAdminUser, getGeneralParameter); 
					selectedPanel
					}})
					
			val tab5: AbstractTab = (new AbstractTab(new Model(getKeyVal("salesLines"))) {
				override def getPanel(panelId: String) =  {
					selectedPanel = SalesLineTabPanel(panelId, isAdminUser, getGeneralParameter);
					selectedPanel
					}})
					
		    val tab6: AbstractTab = (new AbstractTab(new Model(getKeyVal("masterData.generalParameter.dcTab.DCComp"))) {
				override def getPanel(panelId: String) =  {
					selectedPanel = DCSupplierTabPanel(panelId, isAdminUser, getGeneralParameter);
					selectedPanel
					}})					
					
        val tab7: AbstractTab = (new AbstractTab(new Model(getKeyVal("masterData.generalParameter.dcTab.VTOSuppComp"))) {
        override def getPanel(panelId: String) =  {
          selectedPanel = VTOSupplierTabPanel(panelId, isAdminUser, getGeneralParameter,getLoggedInUserID)
          selectedPanel
          }})
        
      /*  As part of Enhance store quantity screen by UFO attributes 
           *   demand a new tab panel is being created */
        val tab8: AbstractTab = (new AbstractTab(new Model(getKeyVal("RowSelector"))) {
        override def getPanel(panelId: String) = {
          selectedPanel = RowSelectorTabPanel(panelId, isAdminUser, getGeneralParameter)
          selectedPanel
        }
      })  
      
      val tab9: AbstractTab = (new AbstractTab(new Model(getKeyVal("interfaces"))) {
        override def getPanel(panelId: String) =  {         
          selectedPanel =InterfacesTabPanel(panelId, getLoggedInUserID, isAdminUser, getGeneralParameter);
          selectedPanel         
          }}) 
          
       val tab10: AbstractTab = (new AbstractTab(new Model(getKeyVal("DeliverDayDCSupplier"))) {
        override def getPanel(panelId: String) =  {         
          selectedPanel =DeliveryDayDCSupTabPanel(panelId, isAdminUser, getGeneralParameter);
          selectedPanel         
          }}) 
          
       val tab11: AbstractTab = (new AbstractTab(new Model(getKeyVal("masterData.generalParameter.DSDSuppWhitelist"))) {
        override def getPanel(panelId: String) =  {
          selectedPanel = SuppWhitelistTabPanel(panelId, isAdminUser, getGeneralParameter,getLoggedInUserID)
          selectedPanel
          }})  
          
         
          
			 // Based on the c02_parameter CONSIDER_UFO_ATTRIBUTES the tab8 should be visible or not 
			if(RootApp.isUFOAttributesReq) tabList = List(tab1, tab2, tab3, tab4, tab5, tab6,tab7,tab8,tab9,tab10,tab11)
			else tabList = List(tab1, tab2, tab3, tab4, tab5, tab6,tab7,tab9,tab10,tab11)
			
		} catch {
			case e: Throwable => log.error("GeneralParameter tab panel loading is failed" ,e)
		}
		
		tabList
	}//end of getTabs
	
	/**
	 * To get the GeneralParameter page object.
	 */
	def getGeneralParameter = this
	
	/**
	 * To know whether the logged in user is admin user or not.
	 * @return true - if logged in user is admin, false otherwise.
	 */
	val isAdminUser = rtSession.isAdminUser	
//	def isLoggedInUserAdmin: Boolean = {
//	  var isAdmin = false		
//		try {
//			val optUsrEnty = getSession().asInstanceOf[RootSession].getLoggedInUser 
//			optUsrEnty.foreach(ue => if (ue._funcID==UserRole.ADMIN) isAdmin=true)
//		} catch {
//			case e: Throwable => log.error("LoggedIn user check for admin is failed:" + e.printStackTrace())
//		} finally {
//			log.info("Is loggedin user admin status:" + isAdmin)
//		}		
//		isAdmin
//		
//		/* Hard Coded Value 
//		log.debug("getGeneralParameter")		
//		true */
//	}//end of isAdminUser
	
	val EDI_EXPORT_ALLOW = "EDI_EXPORT_ALLOW"

	var ediExportAllow = false

	val loadSteeringParamInitialData = {
		try {			
			/* To know whether the edi export is allowed or not */
			ediExportAllow = stpGlue.getValue(EDI_EXPORT_ALLOW)
			log.info("ediExportAllow:" + ediExportAllow)			
		} catch {
			case e: Throwable => log.error("Loading of initial data for steering param is failed:" ,e)
		}
	}// end of loadSteeringParamInitialData
	
	/**
	 * To load the initial data related to PUAR tab, the data 
	 * which is located in this method will not be changed and will be called only once.
	 */	
	val puarInitList: ListBuffer[Int] = new ListBuffer() 
	val slInitList: ListBuffer[Int] = new ListBuffer()
	val storeInitList: ListBuffer[Int] = new ListBuffer()
	var tempStore = -1
	def loadPUARTabInitialData  {
		try {
			puarInitList.clear()
			slInitList.clear()
			storeInitList.clear()
			
			/* To load the initial list of puars, for model dialog 
			 * to create new puar */
			puarInitList.appendAll(puarGlue.loadPUARInitialValues)
			log.debug("puarInitList:" + puarInitList)
			
			/* Get the saleslines and related stores to load the combo */
			var hmActSls = slGlue.getActiveSLs
			
			slInitList.appendAll(hmActSls.keySet)
			hmActSls.foreach { ele =>
        storeInitList.appendAll(slGlue.getAllStores(ele._2))
          }
		} catch {
			case e: Throwable => log.error("Loading of initial data in PUAR, for cutofftimes is failed:" ,e)
		}
	}// end of loadPUARTabInitialData

	/**
	 * To respond on button panel save button
	 */
	def onSaveClick(target: AjaxRequestTarget) {	
		if(selectedPanel.isInstanceOf[SteeringParamTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[SteeringParamTabPanel]
			orgPanel.onSaveClick(target)
		} else if(selectedPanel.isInstanceOf[SalesLineTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[SalesLineTabPanel]
			orgPanel.onSaveClick(target)
		} else if(selectedPanel.isInstanceOf[OrderReportsTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[OrderReportsTabPanel]
			orgPanel.onSaveClick(target)
		} else if(selectedPanel.isInstanceOf[PurchaseAreaTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[PurchaseAreaTabPanel]
			orgPanel.onSaveClick(target)
		} else if(selectedPanel.isInstanceOf[PAXDSupplierTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[PAXDSupplierTabPanel]
			orgPanel.onSaveClick(target)
		} else if(selectedPanel.isInstanceOf[DCSupplierTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[DCSupplierTabPanel]
			orgPanel.onSaveClick(target)
		}    else if(selectedPanel.isInstanceOf[VTOSupplierTabPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[VTOSupplierTabPanel]
      orgPanel.onSaveClick(target)
		}
		else if(selectedPanel.isInstanceOf[SuppWhitelistTabPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[SuppWhitelistTabPanel]
      orgPanel.onSaveClick(target)
		} 	
 		else if(selectedPanel.isInstanceOf[RowSelectorTabPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[RowSelectorTabPanel]
      orgPanel.onSaveClick(target)
    }   
    else if(selectedPanel.isInstanceOf[InterfacesTabPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[InterfacesTabPanel]
      orgPanel.onSaveClick(target)
    }
		else if(selectedPanel.isInstanceOf[DeliveryDayDCSupTabPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[DeliveryDayDCSupTabPanel]
      orgPanel.onSaveClick(target)
    }
  }// end of save click
  
	/**
	 * To respond on button panel cancel button
	 */
  def onCancelClick(target: AjaxRequestTarget) {	
		if(selectedPanel.isInstanceOf[SteeringParamTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[SteeringParamTabPanel]
			orgPanel.onCancelClick(target)
		} else if(selectedPanel.isInstanceOf[SalesLineTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[SalesLineTabPanel]
			orgPanel.onCancelClick(target)
		} else if(selectedPanel.isInstanceOf[OrderReportsTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[OrderReportsTabPanel]
			orgPanel.onCancelClick(target)
		} else if(selectedPanel.isInstanceOf[PurchaseAreaTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[PurchaseAreaTabPanel]
			orgPanel.onCancelClick(target)
		} else if(selectedPanel.isInstanceOf[PAXDSupplierTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[PAXDSupplierTabPanel]
			orgPanel.onCancelClick(target)
		} else if(selectedPanel.isInstanceOf[DCSupplierTabPanel]) {
			var orgPanel = selectedPanel.asInstanceOf[DCSupplierTabPanel]
			orgPanel.onCancelClick(target)
		}else if(selectedPanel.isInstanceOf[VTOSupplierTabPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[VTOSupplierTabPanel]
      orgPanel.onCancelClick(target)
		} else if(selectedPanel.isInstanceOf[SuppWhitelistTabPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[SuppWhitelistTabPanel]
      orgPanel.onCancelClick(target)
		}
    else if(selectedPanel.isInstanceOf[RowSelectorTabPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[RowSelectorTabPanel]
      orgPanel.onCancelClick(target)
    } 
    else if(selectedPanel.isInstanceOf[InterfacesTabPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[InterfacesTabPanel]
      orgPanel.onCancelClick(target)
    } 
		else if(selectedPanel.isInstanceOf[DeliveryDayDCSupTabPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[DeliveryDayDCSupTabPanel]
      orgPanel.onCancelClick(target)
    } 
	}// end of cancel click.

	/**
	 * To do the initial operations of a page
	 */
	override def onInitialize() {
    log.trace("entering onInitialize()")
    super.onInitialize()
    this add parentForm
    log.trace("leaving onInitialize()")    
  }// end of onInitialize	
}// end of GeneralParameter