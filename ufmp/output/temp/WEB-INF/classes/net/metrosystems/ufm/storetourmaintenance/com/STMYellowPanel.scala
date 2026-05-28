package net.metrosystems.ufm.storetourmaintenance.com

import net.metrosystems.ufm.storetourmaintenance.STMScreen
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.panel.MSYellowPanel
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.Component
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.util.UFMLogger.log
import java.util.Date

class STMYellowPanel(id: String, var pageParam: PageParameters, ms: STMScreen) extends MSYellowPanel(id) {

  var isModalEnabled = true

  val modalpanel = new STMFilterPanel(modal.getContentId, modal, pageParam, ms) {
    override protected def onConfigure() = {
      setEnabled(isModalEnabled)
    }
  }

  val yellowPnlForm = new Form("YellowPanelForm")
  this add (yellowPnlForm)
  this.setOutputMarkupId(true)
  yellowPnlForm.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("yellowwmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)

  /**
   * Create an AjaxLink component for each of the Label components used
   */

  val mLinkPuar = MSAjaxLink("showModalpuar",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.puarcmp, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call modallink")
    })
    
    /* this field will be enable in future for future valid stores */

 /* val modallink4 = MSAjaxLink("showModalValidfrom",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.ordDay, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call modallink4")
    })*/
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

    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(400)
    modal.setInitialHeight(200)

    /*
     * The Reason for:
     *    target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  } //end of openModal

  /**
   *  TD Labels - Read the values from the page parameters
   */

  var puar = pageParam.get("paramPUAR")

 /* val isFromFilter = pageParam.get("isFromFilter").toString
  var validFrom = ""

  if (isFromFilter != null && isFromFilter.equals("true")) {
    validFrom = pageParam.get("paramOrdDay").toString
  } else {
    validFrom = ms.session.dateFormat format new Date(System.currentTimeMillis())
  } */

  mLinkPuar.add(MSLabel("vpuar", VarModel(puar)))
 // modallink4.add(new MSLabel("VaFrom", VarModel(validFrom)))

  /**
   * Add all the AjaxLink's components to the Panel
   */

  wmc.add(mLinkPuar)
 // wmc.add(modallink4)
  wmc.add(modal)
  yellowPnlForm.add(wmc)

  /* This method is over ridden to set the  width and height of the modal window.
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */
  override def onInitialize() {
    super.onInitialize()
    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(400)
    modal.setInitialHeight(200)
    modal.setContent(modalpanel)
    add(modal)
  }

}