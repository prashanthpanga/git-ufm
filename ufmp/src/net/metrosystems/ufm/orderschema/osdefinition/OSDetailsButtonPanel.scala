package net.metrosystems.ufm.orderschema.osdefinition

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.util.MSCompVisibility
import net.metrosystems.ufm.orderschema.comp.OStoCSVHelper
import net.metrosystems.ufm.orderschema.osgroupmaintenance.OSGroupScreen
import net.metrosystems.ufm.orderschema.osstoregroupmaintenance.OSStoreScreenMaintenance
import net.metrosystems.base.web.component.link.MSLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.RootAppConstants

class OSDetailsButtonPanel(id: String, mainPage: OSDetailsScreen) extends MSButtonPanel(id) {

  var enableStatus = false
  var isAAVisibile = false
  
  /* Button form */
  val btnPanelForm = new Form("OSGButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)  
  var enableResend = true

  /* Container to hold the button components for Article and Dc block */
  val wmc = new WebMarkupContainer("wmc")

  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)
    
  /* Adding buttons to the button Panel */ 
//#W6S  
//  var refresh = new MSAjaxLink("refresh") {
//    def onClick(target: AjaxRequestTarget) {      
//      log.debug("Do Refresh funcationality")
//      mainPage.doRefresh(target)
//    }
//    def onError(target: AjaxRequestTarget) {}
//    override protected def onConfigure() = {
//      super.onConfigure()
//      setVisibilityAllowed(mainPage.isDataExists)
//    }
//    override protected def getAjaxCallDecorator() = BlockUIBehavior()    
//  } //end of btnOkArtPnl
  val refreshOnClick = (target: AjaxRequestTarget) => {      
      log.debug("Do Refresh functionality")
      log.info(s"${RootAppConstants.TRANS_BEGIN} OS Details Do Refresh process started")
      mainPage.doRefresh(target)
      log.info(s"${RootAppConstants.TRANS_END} OS Details Do Refresh process Ended")
    }
  val refresh = MSAjaxLink("refresh", refreshOnClick, (target: AjaxRequestTarget) => {}, wmc, toolTip = "Refresh")(MSCompSettings(() => mainPage.isDataExists))
  refresh.setOutputMarkupId(true)
  wmc.add(refresh)
  
  /* Adding buttons to the button Panel */
//#W6S  
//  var backToAA = new MSAjaxLink("osdBackToAA") {
//    def onClick(target: AjaxRequestTarget) { 
//      log.debug("Go back to Assortment Artilcle")
//      mainPage.callAssortmentArticle
//    }
//    def onError(target: AjaxRequestTarget) {}
//    override protected def getAjaxCallDecorator() = BlockUIBehavior()
//    override protected def onConfigure() = {
//      super.onConfigure()
//      setVisibilityAllowed(mainPage.isDataExists && isAAVisibile)
//    }
//  } //end of btnOkArtPnl
  val backToAAOnClick = (target: AjaxRequestTarget) => {
      log.debug("Go back to Assortment Article")
      log.info(s"${RootAppConstants.TRANS_BEGIN} OS Details Go back to Assortment Article process started")
      mainPage.callAssortmentArticle
      log.info(s"${RootAppConstants.TRANS_END} OS Details Go back to Assortment Article process Ended")
    }
  val backToAA = MSAjaxLink("osdBackToAA", backToAAOnClick, (target: AjaxRequestTarget) => {} , wmc , toolTip = "Back To Assortment Article")(MSCompSettings(() => mainPage.isDataExists && isAAVisibile))
  backToAA.setOutputMarkupId(true)
  wmc.add(backToAA)
//#W6E
  /* Adding buttons to the button Panel */
//#W6S  
//  var backToStGroup = new MSAjaxLink("osdBackToStGroup") {
//    def onClick(target: AjaxRequestTarget) {      
//      log.debug("Go back to Store Group")      
//      setResponsePage(classOf[OSStoreScreenMaintenance])      
//    }
//    def onError(target: AjaxRequestTarget) {}
//    override protected def onConfigure() = {
//      super.onConfigure()
//      setVisibilityAllowed(mainPage.isDataExists)
//    }
//    override protected def getAjaxCallDecorator() = BlockUIBehavior()    
//  } //end of btnOkArtPnl
  val backToStGroupOnClick = (target: AjaxRequestTarget) => {
      log.debug("Go back to Store Group")   
      log.info(s"${RootAppConstants.TRANS_BEGIN} OS Details Go back to Store Group process started")
      setResponsePage(classOf[OSStoreScreenMaintenance])    
      log.info(s"${RootAppConstants.TRANS_END} OS Details Go back to Store Group process Ended")
    }
  val backToStGroup = MSAjaxLink("osdBackToStGroup", backToStGroupOnClick, (target: AjaxRequestTarget) => {} , wmc ,toolTip = "Back To Store Group")(MSCompSettings(() => mainPage.isDataExists))
  backToStGroup.setOutputMarkupId(true)
  wmc.add(backToStGroup)
//#W6E  
  /* Adding buttons to the button Panel */
//#W6S  
//  var backOS = new MSAjaxLink("backOS") {
//    def onClick(target: AjaxRequestTarget) {      
//      log.debug("Go back to Order Schema")      
//      setResponsePage(classOf[OSGroupScreen], mainPage.pageParam)
//    }
//    def onError(target: AjaxRequestTarget) {}
//    override protected def onConfigure() = {
//      super.onConfigure()
//      setVisibilityAllowed(mainPage.isDataExists)
//    }
//    override protected def getAjaxCallDecorator() = BlockUIBehavior()    
//  } //end of btnOkArtPnl
  val backOSOnClick = (target: AjaxRequestTarget) => {
      log.debug("Go back to Order Schema") 
      log.info(s"${RootAppConstants.TRANS_BEGIN} OS Details Go back to Order Schema process started")
      mainPage.pageParam.set("tranEnd", RootAppConstants.TRANS_END)
      setResponsePage(classOf[OSGroupScreen], mainPage.pageParam)      
      log.info(s"${RootAppConstants.TRANS_END} OS Details Go back to Order Schema process Ended")
    }
  val backOS = MSAjaxLink("backOS", backOSOnClick,(target: AjaxRequestTarget) => {} , wmc,toolTip = "Back To OS")(MSCompSettings(() => mainPage.isDataExists))
//#W6E  
  backOS.setOutputMarkupId(true)
  wmc.add(backOS)  
  
  
  
//Commented as this button is not needed any more  
//  var resend = new MSAjaxLink("osdResend") {
//    def onClick(target: AjaxRequestTarget) {
//      //mainPage.osGroupPnl.doResend(target)
//      log.debug("Do resend")
//    }
//    def onError(target: AjaxRequestTarget) {}
//    override protected def onConfigure() = {
//      super.onConfigure()
//      //setVisibilityAllowed(enableResend)
//      setVisibilityAllowed(false)
//      setEnabled(true)
//    }
//
//    //override protected def getAjaxCallDecorator() = BlockUIBehavior()    
//    /* To get the confirmation dialog before export and on Ok also shows the wait cursor */
//    override def getAjaxCallDecorator(): IAjaxCallDecorator = {
//      new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
//        override def preDecorateScript(script: CharSequence): CharSequence = {
//          var conMsg = mainPage.getKeyVal("areYouSureDoYouWantToExport")
//          "if(!confirm('" + conMsg + "')) {return false;}" +
//            "else {$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"../../.././img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}" + script
//        }
//        override def decorateOnSuccessScript(comp: Component, script: CharSequence): CharSequence = {
//          "$.unblockUI();" + script
//        }
//        override def decorateOnFailureScript(comp: Component, script: CharSequence): CharSequence = {
//          "$.unblockUI();" + script
//        }
//      };
//    } //end of getAjaxCallDecorator
//  } //end of ArtDcExport
//  resend.setOutputMarkupId(true)
//  wmc.add(resend)
  
//  var resendDisable = new MSAjaxLink("osdResendDisable") {
//    def onClick(target: AjaxRequestTarget) {}
//    def onError(target: AjaxRequestTarget) {}
//
//    override protected def onConfigure() = {
//      super.onConfigure()
//      //setVisibilityAllowed(!enableResend)
//      setVisibilityAllowed(false)
//      setEnabled(false)
//    }
//  } //end of btnCancelArt
//  resendDisable.setOutputMarkupId(true)
//  wmc.add(resendDisable)

  /* CSV Export*/
  val osToCsvMCS = MSCompSettings(()=>true)
  var osToCsv = new MSLink("downloadOStoCSV", () =>
    (OStoCSVHelper.osToCsv(mainPage.pageParam.get("paramPUAR").toString, mainPage.selGroup, mainPage)), "OStoCSV") with MSCompVisibility {
    var msSettings = osToCsvMCS
  }
  osToCsv.setOutputMarkupId(true)

  // QC: 18181 : wmc.add(osToCsv)
  
    /* XML Export*/
  val osToXMLMCS = MSCompSettings(()=>true)
  var osToXML = new MSLink("downloadOsToXML", () =>
    (OStoCSVHelper.osToXml(mainPage.pageParam.get("paramPUAR").toString, mainPage.selGroup, mainPage)), "OSToXML") with MSCompVisibility {
    var msSettings = osToXMLMCS
  }
  osToXML.setOutputMarkupId(true)

  wmc.add(osToXML)
  
  /* Container to hold the button components for Store block */

  /* To enable/disable the save button */
  def setResendBtnStatus(isResendReq: Boolean, target: AjaxRequestTarget) = {
    this.enableResend = isResendReq
    target.add(wmc)
  } //end of setSaveEnabled

    /* To enable/disable the save button */
  def setBtnEnabled(isEnabled: Boolean, target: AjaxRequestTarget) = {
    this.enableStatus = isEnabled  	
  	target.add(wmc)  	
  }//end of setSaveEnabled 
  
  def setAAVisible(isAAVisbible: Boolean) = {
    this.isAAVisibile = isAAVisbible
    //target.add(wmc)
  }
}//end of StockAssignButtonPanel