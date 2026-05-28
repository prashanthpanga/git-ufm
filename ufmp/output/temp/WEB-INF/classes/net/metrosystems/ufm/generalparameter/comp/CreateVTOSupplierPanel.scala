package net.metrosystems.ufm.generalparameter.comp

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.generalparameter.entity.VTOSuppResultEntity
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.form.DropDownChoice
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootApp
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import javax.xml.crypto.dsig.keyinfo.KeyValue
import net.metrosystems.base.web.RootAppConstants
/**
 * This panel is to create a new cutoff time
 * User will give his input and on clicking a new cuttoff time will be added
 */
class CreateVTOSupplierPanel(id: String, window: MSModalWindow,
  parent: VTOSupplierTabPanel, gen:GeneralParameter) extends MSFilterPanel(id, window) {
  var TradingTypeList = List[String]()
  var isSupSrchBlockVisible = false
  var selSupEnty: VTOSuppResultEntity = null
  
  parent.newTradtype = RootAppConstants.TRADINGTYPE
  parent.newFileType= RootAppConstants.TRADINGFILETYPE

  val form = new Form("AddVTOSupplierForm")
  form.setOutputMarkupId(true)
  this add form
  add(form)

  //var paxdSupplier = MSRichGenTextField("paxdSuppNo", VarModel(parent.addPaxdSuppEntity.supplierNo, parent.addPaxdSuppEntity.supplierNo_=), classOf[Int])
  var vtoSupplierTxt = MSRichGenTextField("vtoSuppNo", VarModel(parent.newVTOSuppNo, parent.newVTOSuppNo_=))
  vtoSupplierTxt.setOutputMarkupId(true)
  vtoSupplierTxt.add(new PatternValidator("[0-9,; ]+"))
  form.add(vtoSupplierTxt)
  f7FocusComp = vtoSupplierTxt

  var vtoSupNameTxt = MSRichGenTextField[String]("supName", VarModel(parent.newVTOSupName, parent.newVTOSupName_=), form)
  vtoSupNameTxt.setOutputMarkupId(true)

  
  var supSrchBtn = MSAjaxSubmitLink("supSrchBtn", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      doSupSrchExecute(target)
      //position modal window to center
      //target.appendJavaScript("Wicket.Window.get().center();")
      // ms.rootPageParameters.set("srchClick", "true")
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.error("Error occured")
    })
  form.add(supSrchBtn)
  /**
   * onExecute for supplier form
   */
  def doSupSrchExecute = (target: AjaxRequestTarget) => {
    gen.removeMsg(target)
    log.info("supplier search called with criteria No: " + parent.newVTOSuppNo + " ************* name: " + parent.newVTOSupName)
    try {
      var sbRes = isValidSupCriteria()
      if (sbRes.length <= 0) {
        val supList = parent.vtoSuppGlue.getSupplierList((if (parent.newVTOSuppNo != null) parent.newVTOSuppNo.toInt else 0), parent.newVTOSupName, parent.newTradtype)
        if (supList.size > 1) {
          val supRsltPanel = new VTOSuppResultPanel("supRsltPanel", supList.toList, this)
          supBlockWmc addOrReplace (supRsltPanel)
          isSupSrchBlockVisible = true
          //target.appendJavaScript("Wicket.Window.get().content.style.height = '660px';")
        } else {
          isSupSrchBlockVisible = false
          if (supList.isEmpty) gen.showInfo("noSupData", target) else {
            parent.newVTOSuppNo_=(supList.head.supNo.toString())
            parent.newVTOSupName_=(supList.head.supName)
            target.add(vtoSupplierTxt)
            target.add(vtoSupNameTxt)
          }
          //target.appendJavaScript("Wicket.Window.get().content.style.height = '500px';")
        }
        target.add(supBlockWmc)
      } else {
        gen.showErrorMsg(sbRes.toString(), target)
      }
    } catch {
      case e: Exception =>
        log.error(" Loading article is failed :", e)
        gen.showErrorMsg("In memory data not loaded.Please contact Administrator...", target)
    }
  } //end of onExecute  

  def isValidSupCriteria(): StringBuffer = {
    var sb: StringBuffer = new StringBuffer()
    if ((parent.newVTOSuppNo == null || parent.newVTOSuppNo.trim().equals(""))
      && (parent.newVTOSupName == null || parent.newVTOSupName.trim().equals(""))) {
      sb.append(gen.getKeyVal("noSupCriteria"))
      //sb.append("noSupCriteria")
    }
    sb
  } //end of isValidSupCriteria

  /**
   *  On change event on Supplier No
   */
  vtoSupplierTxt.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      parent.newVTOSupName_=("")
      target.add(vtoSupNameTxt)
      clearSupBlock(target)
    }
  })

  /**
   * To clear the supplier block. called while closing the modal window
   *
   */
  def clearSupBlock(target: AjaxRequestTarget) = {
    isSupSrchBlockVisible = false
    //target.appendJavaScript("Wicket.Window.get().content.style.height = '500px';")
    //target.appendJavaScript("Wicket.Window.get().center();")
    target.add(supBlockWmc)
  } //end of clearSupBlock  
    /**wmc for sup srch -- create and add to panel*/
  val supBlockWmc = MSWebMarkupContainer("supBlockWmc")(MSCompSettings(() => isSupSrchBlockVisible, () => true))
  supBlockWmc.setOutputMarkupId(true)
  supBlockWmc.setOutputMarkupPlaceholderTag(true)
  form.add(supBlockWmc)
  /* If we use MSSubmitLink, the form is not submitting properly, so replaced with
   * AjaxSubmitLink */
  var okSubmitLink = new MSSubmitLink("a", null) {
    override def onSubmit() { /* Nothing to do */ }
  }

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      onExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okButton)

  def onExecute = (target: AjaxRequestTarget) => {
    try {
      if (parent.newVTOSuppNo != null && !parent.newVTOSuppNo.equals("")) {
        if (parent.addNewVTOSupplier(target)) {
          target.add(getPage())
          window.close(target)
        }
      } else gen.showError("supplierNumMandatory", target)
    } catch {
      case e: Throwable => ("", e)
    }
  }
  /**
   * To respond cancel button
   */
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => { onAbort(target) },
    (target: AjaxRequestTarget) => { onAbort(target) },
    form)

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    window.close(target)
  }
  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
      target.add(getPage())
      true
    }
  })

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
  /**To change sup no, sup name dynamically when different supplier is selected from supplier search panel*/
  def changeSup(selSup: VTOSuppResultEntity, target: AjaxRequestTarget): Unit = {
    parent.newVTOSuppNo_=(selSup.supNo.toString())
    parent.newVTOSupName_=(selSup.supName)
    target add vtoSupplierTxt
    target add vtoSupNameTxt
  } //end of changeSup
 def setSupplierResultEntity(entity: VTOSuppResultEntity) = selSupEnty_=(entity)
}