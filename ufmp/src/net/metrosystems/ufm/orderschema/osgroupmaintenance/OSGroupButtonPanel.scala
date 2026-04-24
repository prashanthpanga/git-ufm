package net.metrosystems.ufm.orderschema.osgroupmaintenance

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.orderschema.entity.OSGroupEntity
import net.metrosystems.ufm.orderschema.entity.OSGroupDefEntity
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.RootAppConstants

class OSGroupButtonPanel(id: String, mainPage: OSGroupScreen) extends MSButtonPanel(id) {
  val session = getSession().asInstanceOf[RootSession]
  var isAAVisibile = false
  
  /* Button form */
  val btnPanelForm = new Form("OSGButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  var isDataExists = true //(mainPage.masterArtDcStList != null && mainPage.masterArtDcStList.size > 0)
  var enableResend = true

  /* Container to hold the button components for Article and Dc block */
  val wmc = new WebMarkupContainer("wmc")

  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)

//  var resend = new MSAjaxLink("osgResend") {
//    def onClick(target: AjaxRequestTarget) {
//      mainPage.osGroupPnl.doResend(target)
//    }
//    def onError(target: AjaxRequestTarget) {}
//    override protected def onConfigure() = {
//      setVisibilityAllowed(enableResend)
//      setEnabled(false)
//    }
//
//    //override protected def getAjaxCallDecorator() = new BlockUIDecorator(true)    
//    /* To get the confirmation dialog before export and on Ok also shows the wait cursor */
//    override def getAjaxCallDecorator(): IAjaxCallDecorator = {
//      return new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
//        override def preDecorateScript(script: CharSequence): CharSequence = {
//          var conMsg = getKeyVal("areYouSureDoYouWantToExport")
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

//  var resendDisable = new MSAjaxLink("osgResendDisable") {
//    def onClick(target: AjaxRequestTarget) {}
//    def onError(target: AjaxRequestTarget) {}
//
//    override protected def onConfigure() = {
//      setVisibilityAllowed(!enableResend)
//      setEnabled(false)
//    }
//  } //end of btnCancelArt
//  resendDisable.setOutputMarkupId(true)
//  wmc.add(resendDisable)

  var refresh = MSAjaxLink("osgRefresh", 
    (target: AjaxRequestTarget) => {
      mainPage.osGroupPnl.doRefresh(target)
    },(target: AjaxRequestTarget) => {}, wmc,toolTip="Refresh")
  refresh.setOutputMarkupId(true)
    
   /* Adding buttons to the button Panel */
  var backToAA = MSAjaxLink("osdBackToAA", 
    (target: AjaxRequestTarget) => { 
      log.debug("Go back to Assortment Artilcle")
      log.info(s"${RootAppConstants.TRANS_BEGIN} OSGroup Go back to Assortment Artilcle Process started")
      mainPage.callAssortmentArticle
      log.info(s"${RootAppConstants.TRANS_END} OSGroup Go back to Assortment Artilcle Process Ended")
    },(target: AjaxRequestTarget) => {} ,wmc,toolTip="Assortment Artilcle")(MSCompSettings(() => mainPage.showGroups && isAAVisibile))
  backToAA.setOutputMarkupId(true)
  
  /* Adding buttons to the button Panel */
  var backToOrderSchema = MSAjaxLink("BackToOrderSchema", 
    (target: AjaxRequestTarget) => {
      log.debug("Go back to order schecma")
      log.info(s"${RootAppConstants.TRANS_BEGIN} Go back to order schecma process started")
      
      /* Set os sel puar and osgroup to session and open the osdetails */
      val osdSelPuarOpt = session.capture.get(session.sel_puar)
      if (osdSelPuarOpt != None) session.capture.put(session.sel_puar, osdSelPuarOpt.get)
      val osdSelGrpOpt = session.capture.get(session.os_sel_group)
      if (osdSelGrpOpt != None) {
        val osgEnty = osdSelGrpOpt.get.asInstanceOf[OSGroupEntity]
        session.capture.put(session.osd_sel_group, osgEnty.name)
      }
      
      val osdSelGrpDefOpt = session.capture.get(session.os_sel_grp_def)
      /* QC_18800 fix by adding additional check osdSelGrpDefOpt.get != null */
      if (osdSelGrpDefOpt != None && osdSelGrpDefOpt.get != null && osdSelGrpOpt.get != null) {
        val osDefEnty = osdSelGrpDefOpt.get.asInstanceOf[OSGroupDefEntity]
        session.capture.put(session.osd_sel_grp_def, osDefEnty._id.get)
      }
      
      log.debug("Sel puar and group name" + session.capture.get(session.sel_puar) + "  " + session.capture.get(session.os_sel_group))

      setResponsePage(classOf[OSDetailsScreen])
      log.info(s"${RootAppConstants.TRANS_END} Go back to order schecma ended")
    },(target: AjaxRequestTarget) => {}, wmc,toolTip="Order Schema")

  backToOrderSchema.setOutputMarkupId(true)
  wmc.add(backToOrderSchema)
  
  def setAAVisible(isAAVisbible: Boolean) = {
    this.isAAVisibile = isAAVisbible
    //target.add(wmc)
  }

//  /* Container to hold the button components for Store block */
//
//  /* To enable/disable the save button */
//  def setResendBtnStatus(isResendReq: Boolean, target: AjaxRequestTarget) = {
//    this.enableResend = isResendReq
//    target.add(wmc)
//  } //end of setSaveEnabled
}//end of StockAssignButtonPanel