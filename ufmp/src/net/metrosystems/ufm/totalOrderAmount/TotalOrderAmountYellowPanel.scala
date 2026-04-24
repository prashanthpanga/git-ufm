package net.metrosystems.ufm.totalOrderAmount

import scala.collection.JavaConversions.asScalaBuffer
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.link.MSAjaxLink

class TotalOrderAmountYellowPanel(id: String, var pageParam: PageParameters, ms : TotalOrderAmount) extends MSYellowPanel(id) {

  val modalpanel = new TotalOrderAmountFilterPanel(modal.getContentId, modal, pageParam, ms:TotalOrderAmount)  

  //val dateFormat = DateFormat.getDateInstance( DateFormat.MEDIUM, getSession.getLocale).asInstanceOf[SimpleDateFormat]
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat

  val modallink = MSAjaxLink("showModalEksg", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.eksg, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink")
    })
  modallink.setOutputMarkupId(true)

  val modallink2 = MSAjaxLink("showModalSupplier", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.supplier, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call modallink2")
    })

  val modallink3 = MSAjaxLink("showModalOrder", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.orderDate, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call modallink3")
    })

  val modallink4 = MSAjaxLink("showModalDelivery", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.deliveryDateFrom, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink4")
    })

  /**
   * *************
   * How to Set focus to a Modal window:
   * target.focusComponent(component)
   * This will do the trick, when component is equal to the name of your panel
   * that is the content of the modal window and then the component name itself.
   *
   * appenJavaScript in this Case will NOT work.
   * Reason for this:
   * at the end of an Ajax operation Wicket trys to set the focus back to
   * the component that initialised the Ajax behavior. Therefor it will override
   * your focus settings.
   * with target.focusComponent on the other Hand you change this regular wicket
   * behavior to not focus the calling component but the component you want.
   * ************
   */
  def openModal(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)
    /*
     * The Reason for:
     * 		target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }

  // TH Labels
  var vSuppl = ""

  // TD Labels
  var vEKSG = pageParam.getValues("eksg").head.toString
  if (pageParam.getValues("supplier").head.toString != "") { vSuppl = pageParam.getValues("supplier").head.toString }
  else { vSuppl = "All" }
  var vBestDat = pageParam.getValues("orderday").head.toString
  var vLiefDat = pageParam.getValues("deliveryfrom").head.toString

  if (pageParam.getValues("deliveryfrom").head.toString != pageParam.getValues("deliveryuntil").head.toString) {
    vLiefDat = vLiefDat + " - " + pageParam.getValues("deliveryuntil").head.toString
  }

  modallink.add(new MSLabel("vEKSG", VarModel(vEKSG)))
  modallink2.add(new MSLabel("vSuppl", VarModel(vSuppl)))
  modallink3.add(new MSLabel("vBestDat", VarModel(vBestDat)))
  modallink4.add(new MSLabel("vLiefDat", VarModel(vLiefDat)))

  add(modallink)
  add(modallink2)
  add(modallink3)
  add(modallink4)

}
