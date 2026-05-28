package net.metrosystems.ufm.storeordertransfer.comp

import java.util.Date
import net.metrosystems.base.web.component.panel.MSYellowPanel
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.session.RootSession
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.Component
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.ufm.storeordertransfer.StOrdTransferScreen
import net.metrosystems.base.util.DateUtil

class StOrdTransYellowPanel(id: String, var pageParam: PageParameters, mainPage: StOrdTransferScreen) extends MSYellowPanel(id) {

  /** Create a modal window component and add it to the Panel */
  val modalpanel = new StOrdTransFilterPanel(modal.getContentId, modal, pageParam, mainPage)
  
  val dateFormat = mainPage.rootSession.dateFormat
  
  /** Create Form */
  val yellowPnlForm = new Form("YellowPanelForm")
  this add (yellowPnlForm)
  this.setOutputMarkupId(true)
  yellowPnlForm.setOutputMarkupId(true)

  /** Create WMC */
  val wmc = new WebMarkupContainer("yellowwmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)

  /**Create link for PUAR */
  val puarModalLink = MSAjaxLink("showModalPuar", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.purArea, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call puar modallink")
    })
  puarModalLink.setOutputMarkupId(true)

  /** Create link for SL*/
  val sLModalLink = MSAjaxLink("showModalSL", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.sL, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call sl modallink")
    })
  sLModalLink.setOutputMarkupId(true)
  
  /** Create link for Order date*/
  val ordDayModalLink = MSAjaxLink("showModalOrderDay", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.ordDay, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call order day modallink")
    })
  ordDayModalLink.setOutputMarkupId(true)

  /**
   * *************
   * How to Set focus to a Modal window:
   * target.focusComponent(component)
   * This will do the trick, when component is equal to the name of your panel
   * that is the content of the modal window and then the component name itself.
   *
   * appendJavaScript in this Case will NOT work.
   * Reason for this:
   * at the end of an Ajax operation Wicket tries to set the focus back to
   * the component that initialized the Ajax behavior. Therefore it will override
   * your focus settings.
   * with target.focusComponent on the other Hand you change this regular wicket
   * behavior to not focus the calling component but the component you want.
   * ************
   */
  def openModal(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }

  var vPuar = pageParam.get("paramPUAR").toString
  val vSL = pageParam.get("paramSL").toString

  //to be modified
  pageParam.set("isFromFilter", "true")
  
  val isFromFilter = pageParam.get("isFromfilter").toString
  var vOrderDay = ""

  if (isFromFilter != null && isFromFilter.equals("true")) {
       vOrderDay = pageParam.get("paramOrdDay").toString
  } else {
       vOrderDay = dateFormat format DateUtil.today
  }
  sLModalLink.add(MSLabel("vSL", VarModel(vSL)))
  puarModalLink.add(MSLabel("vPuar", VarModel(vPuar)))
  ordDayModalLink.add(MSLabel("vOrderDay", VarModel(vOrderDay)))

  /**
   * Add all the AjaxLink's components to the Panel
   */
  wmc.add(puarModalLink)
  wmc.add(sLModalLink)
  wmc.add(ordDayModalLink)
  yellowPnlForm.add(wmc)

  /** This method is over ridden to set the  width and height of the modal window.
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */
  override def onInitialize() {
    super.onInitialize()
    /** To set the initial width and height of a filter dialog */
    modal.setInitialWidth(550)
    modal.setInitialHeight(365)
    /** To set the content of the filter dialog*/
    modal.setContent(modalpanel)
    add(modal)
  }

}