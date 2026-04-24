package net.metrosystems.ufm.projectarticle.comp

import scala.collection.JavaConversions.asScalaBuffer
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.link.MSAjaxLink
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.behavior.AttributeAppender
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.ufm.projectarticle.ProjectArtScreen
import net.metrosystems.base.web.component.util.MSCompSettings

class ProjectArtYellowPanel(id: String, var pageParam: PageParameters, ms: ProjectArtScreen) extends MSYellowPanel(id) {

  /** Create a modal window component and add it to the Panel */
  /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
  //  val modalpanel = new ProjectArtFilterPanel(modal.getContentId, modal, pageParam, ms)
  var isModalEnabled = true
  val modalpanel = new ProjectArtFilterPanel(modal.getContentId, modal, pageParam, ms) {
      override protected def onConfigure() = {
        setEnabled(isModalEnabled)
      } 
  }  
  var showLink = false

  /** Create form and wmc */
  val yellowPnlForm = new Form("YellowForm")
  this add (yellowPnlForm)
  this.setOutputMarkupId(true)
  yellowPnlForm.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)

  /** create links, labels and add them to yellow panel at the end*/

  val puarLink = MSAjaxLink("showModelPuar",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.puar, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call Puar")
    })
  puarLink.setOutputMarkupId(true)

  val proNameLink = MSAjaxLink("showModalProName",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.proName, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call Project Name")
    })
  proNameLink.setOutputMarkupId(true)
  
  val ibcLink = MSAjaxLink("showModelBlock",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.intraDay, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call intraDay Block")
    })
  ibcLink.setOutputMarkupId(true)


   

  /** To display the additional filter image */
  var adlFilterImg = MSAjaxLink("additionalFilter",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.artNos, target)
    }, (target: AjaxRequestTarget)=> {})(MSCompSettings(()=>ms.filterImg))
  adlFilterImg.setOutputMarkupId(true)
  adlFilterImg.setOutputMarkupPlaceholderTag(true)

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
  } //end openModal

  /** Get the page parameters */
  var vPuar = pageParam.get("paramPuar").toString()
  var vProName = pageParam.get("paramProName").toString()
  var vIbcType = pageParam.get("paramIbc").toString()

  /**Prepare labels and their models*/
  puarLink.add(MSLabel("puar", VarModel(vPuar)))
  proNameLink.add(MSLabel("proName", VarModel(vProName)))
  ibcLink.add(MSLabel("block", VarModel(vIbcType)))

  /** visibility of additional filter img*/
  var vSgNr = pageParam.get("paramSgNr").toString()
  var vArtNos = pageParam.get("paramArtNos").toString()
  var vArtDesc = pageParam.get("paramArtDesc").toString()

  ms.filterImg = if (((vSgNr != null && vSgNr.trim().size > 0) ||
    (vArtNos != null && vArtNos.trim().size > 0) ||
    (vArtDesc != null && vArtDesc.trim().size > 0))) true else false

  /** Add all the AjaxLink's components to the Panel */
  wmc.add(puarLink)
  wmc.add(proNameLink)
  wmc.add(ibcLink)
  wmc.add(adlFilterImg)

  yellowPnlForm.add(wmc)

  /** This method is over ridden to set the  width and height of the modal window.*/
  override def onInitialize() {
    super.onInitialize()
    /** To set the initial width and height of a filter dialog */
    modal.setInitialWidth(550)
    modal.setInitialHeight(370)
    modal.setContent(modalpanel)
    add(modal)
  } //end of onInitialize

}//end of ProjectArtYellowPanel.