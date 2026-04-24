package net.metrosystems.ufm.generalparameter.comp

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.Component
import org.apache.wicket.ajax.attributes.AjaxCallListener
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import scala.collection.mutable.ListBuffer

class GenParamButtonPanel(id: String, mainPage: GeneralParameter) extends MSSaveCancelButtonPanel(id) {
  val btnPanelForm = new Form("GenParamButtonForm")

  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)
  var enableStatus = false
  var enableOnlyCancel = false
  val wmc = new WebMarkupContainer("buttonwmc")
  wmc.setOutputMarkupId(true)
  btnPanelForm.add(wmc)

  /** Adding save button to the button Panel */
//#W6S  
//  var btnSaveDisable = new MSAjaxLink("okbtnDisable") {
//    def onClick(target: AjaxRequestTarget) {}
//    def onError(target: AjaxRequestTarget) { log.debug("save error") }
//    override protected def onConfigure() = {
//      setVisibilityAllowed(!enableStatus)
//      setEnabled(false)
//    }
//  }
//  btnSaveDisable.setOutputMarkupId(true)
//  wmc.add(btnSaveDisable)
  val okBtnDisableSetting = MSCompSettings(() => { !enableStatus }, () => { false })
  val btnSaveDisable = MSAjaxLink("okbtnDisable",
    (target: AjaxRequestTarget) => {},
    (target: AjaxRequestTarget) => { log.debug("save error") },
    wmc,toolTip = "save")(okBtnDisableSetting) 
  btnSaveDisable.setOutputMarkupId(true)
//#W6E
  /** Adding save button to the button Panel */
  //#W6S
  /*
  var btnSave = new MSAjaxLink("okbtn") {
    def onClick(target: AjaxRequestTarget) {
      log.debug("This is button panel ok click ")
      mainPage.onSaveClick(target)
    }
    def onError(target: AjaxRequestTarget) { log.debug("save error") }
    //    override def getAjaxCallDecorator() = { BlockUIBehavior(); }

    /**
     * Demand 112776 copy Supplier period -ass
     * ---------------------------------------
     * Each Element of column Copy Supplier Period from PurchaseAreaTabPanel
     * will be checked if value is bigger than 30. This check is not working
     * on each row separately!
     */
    override def getAjaxCallDecorator() = {
      BlockUIBehavior();
      new AjaxCallDecorator() {

        var conMsg = mainPage.getKeyVal("possibleExtensionNightrun")

        override def decorateScript(c: Component, script: CharSequence) = {
          if (mainPage.selectedPanel.isInstanceOf[PurchaseAreaTabPanel]) {
            """
        	  var over= "false"; 	
        	  var textboxes = $('#puartable').find('.jscheck');
        	  textboxes.each(function() {
        	  if(parseInt($(this).val()) > 30 ){
        	  	over = "true";};  
        	  });
        	  if(over == "true"){
        	  if(!confirm('""" + conMsg + """')){
        	  	$('#""" + btnCancel.getMarkupId() + """').trigger('click'); 
        		return false;
        	  	};	
        	  };""" + script
          } else {
            "" + script }
          }
        }
      }

    override protected def onConfigure() = {
      setVisibilityAllowed(enableStatus && !enableOnlyCancel)
      setEnabled(enableStatus && mainPage.isAdminUser)
    }
  } //end of btnSave
  btnSave.setOutputMarkupId(true) */
  val saveBtnSetting = MSCompSettings(() => { enableStatus }, () => { enableStatus && mainPage.isAdminUser })
  val acl = new AjaxCallListener {
    val conMsg = mainPage.getKeyVal("possibleExtensionNightrun")
    override def getPrecondition(comp: Component): CharSequence = {
      if (mainPage.selectedPanel.isInstanceOf[PurchaseAreaTabPanel]) {
        """
        	  var over= "false"; 	
        	  var textboxes = $('#puartable').find('.jscheck');
        	  textboxes.each(function() {
        	  if(parseInt($(this).val()) > 30 ){
        	  	over = "true";}  
        	  });
        	  if(over == "true"){
        	  if(!confirm('""" + conMsg + """')){
        		return false;
        	  	}
        	  }
        """
      } else ""
    }

  }
  val saveAjaxSettings = MSAjaxSettings(acl, saveBtnSetting)
  val btnSave = MSAjaxLink("okbtn",
    (target: AjaxRequestTarget) => {mainPage.onSaveClick(target)},
    (target: AjaxRequestTarget) => { log.debug("save error") },
    wmc,toolTip="save")(saveAjaxSettings)
  btnSave.setOutputMarkupId(true)
  val buttonSave=btnSave
//#W6E

  /** Adding cancel button to the button Panel */
//#W6S  
//  var btnCancelDisable = new MSAjaxLink("cancelbtnDisable") {
//    def onClick(target: AjaxRequestTarget) {}
//    def onError(target: AjaxRequestTarget) {}
//    override protected def onConfigure() = {
//      setVisibilityAllowed(!enableStatus)
//      setEnabled(false)
//    }
//  } //end of btnCancel
//  btnCancelDisable.setOutputMarkupId(true)
//  wmc.add(btnCancelDisable)
  var btnCancelDisable = MSAjaxLink("cancelbtnDisable",
      (target: AjaxRequestTarget)=> {},
      (target: AjaxRequestTarget)=> {},
      wmc,toolTip="Refresh")(okBtnDisableSetting) //end of btnCancel
  btnCancelDisable.setOutputMarkupId(true)
//#W6E
  /** Adding cancel button to the button Panel */
//  var btnCancel = new MSAjaxLink("cancelbtn") {
//    def onClick(target: AjaxRequestTarget) {
//      log.debug("This is button panel cancel click ")
//      mainPage.onCancelClick(target)
//    }
//    def onError(target: AjaxRequestTarget) { log.debug("cancel error") }
//    override protected def getAjaxCallDecorator() = {
//      BlockUIBehavior();
//    }
//    override protected def onConfigure() = {
//      setVisibilityAllowed(enableStatus)
//      setEnabled(enableStatus && mainPage.isAdminUser)
//    }
//  } //end of btnCancel
//  btnCancel.setOutputMarkupId(true)
//  wmc.add(btnCancel)
  val btnCancelMSCS = MSCompSettings(() => enableStatus, () => enableStatus && mainPage.isAdminUser)
  val btnCancel = MSAjaxLink("cancelbtn",
      (target: AjaxRequestTarget)=> {
      log.debug("This is button panel cancel click ")
      mainPage.onCancelClick(target)
    },(target: AjaxRequestTarget)=> { log.debug("cancel error") },
    wmc,toolTip="Refresh")(btnCancelMSCS)
//#W6E    

  /* To enable/disable the save button */
  def setBtnEnabled(isEnabled: Boolean, target: AjaxRequestTarget) = {
    this.enableStatus = isEnabled
    target.add(wmc)
  } //end of setSaveEnabled

  def setBtnCancelEnabledExclusive(isEnabled: Boolean) = {
    this.enableOnlyCancel = isEnabled
  }

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(btnPanelForm, "onblur");
}//end of GenParamButtonPanel