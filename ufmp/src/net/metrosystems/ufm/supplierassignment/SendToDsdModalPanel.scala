package net.metrosystems.ufm.supplierassignment

/*import net.metrosystems.base.web.behavior.BlockUIDecorator
import net.metrosystems.base.web.behavior.RuturnBehavior*/
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.model.ResourceModel
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.model.VarModel
import java.util.Date
import org.apache.wicket.markup.html.form.DropDownChoice
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink


class SendToDsdModalPanel(id: String, modal: MSModalWindow, parent: SAScreen) extends Panel(id) {
  val title = new ResourceModel("dsdDelDay").getObject().trim()
  modal.setTitle(title);
  setOutputMarkupId(true)
  
  var sendToDsdForm = new Form("sendToDsdForm")
  add(sendToDsdForm)
  sendToDsdForm.setOutputMarkupId(true)
  
  val deliveryDaySID = new MSRichDateTextField("deliveryDaySID", VarModel(parent.dsdDeliveryDay, parent.dsdDeliveryDay_=))
  deliveryDaySID.setOutputMarkupId(true)
  sendToDsdForm.add(deliveryDaySID)
  deliveryDaySID.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (!DateUtil.isPastDate(parent.dsdDeliveryDay)) {
         parent.removeMsg(target)
      }
    }
  })
  
  /** OK button of the dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", sendToDsdForm,
    (target: AjaxRequestTarget, form: Form[_]) => {
      if(DateUtil.isPastDate(parent.dsdDeliveryDay)) {
        parent.showError("dsdDeliveryDayPast", target)
      } else {
        onExecute(target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  sendToDsdForm.add(okSubmitLink)

  /** Cancel button of the dialog */
  var cancelLink = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    }
  )
  sendToDsdForm.add(cancelLink)

  def onExecute = (target: AjaxRequestTarget) => {
    try {
      parent.removeMsg(target)
      parent.operations.doSendToDSD(target)
    } catch {
      case e: Exception => {
        log.error("Article searh is failed for a given criteria:" ,e)
        parent.showInfo("articleSearchFailed", target)
      }
    }
  }
  
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    parent.removeMsg(target)
//    target.add(getPage())
    modal.close(target)
  }
  
  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  //AjaxFormValidatingBehavior.addToAllFormComponents(sendToDsdForm, "onblur");
}