package net.metrosystems.ufm.project.comp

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
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.dsd.DSDOrdScreen
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.behavior.AttributeAppender
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.project.ProjectScreen
import net.metrosystems.base.web.component.checkbox.MSCheckBox

class ProjectYellowPanel(id: String, var pageParam: PageParameters, ms: ProjectScreen) extends MSYellowPanel(id) {

  /** Create a modal window component and add it to the Panel */
  /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
  //  val modalpanel = new ProjectFilterPanel(modal.getContentId, modal, pageParam, ms)
  var isModalEnabled = true
  val modalpanel = new ProjectFilterPanel(modal.getContentId, modal, pageParam, ms) {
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

  val newLink = MSAjaxLink("showModelNew", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.st_new, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call New")
    })
  newLink.setOutputMarkupId(true)

  val openLink = MSAjaxLink("showModalOpen", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.open, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call OPEN")
    })
  openLink.setOutputMarkupId(true)

  val inWorkLink = MSAjaxLink("showModalInWork", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.inWork, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call InWork")
    })
  inWorkLink.setOutputMarkupId(true)

  val inPrepLink = MSAjaxLink("showModalInPrep", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.inPrep, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call Store INPREP")
    })
  inPrepLink.setOutputMarkupId(true)

  val closedLink = MSAjaxLink("showModalClosed", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.closed, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call CLOSED")
    })
  closedLink.setOutputMarkupId(true)

  /** To display the additional filter image */
  var adlFilterImg = MSAjaxLink("additionalFilter", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.proName, target)
    })(MSCompSettings(() => ms.filterImg))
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
  var vNew = pageParam.get("paramNew").toBoolean()
  var vOpen = pageParam.get("paramOpen").toBoolean()
  var vInWork = pageParam.get("paramInWork").toBoolean()
  var vInPrep = pageParam.get("paramInPrep").toBoolean()
  var vClosed = pageParam.get("paramClosed").toBoolean()
  var vProName = pageParam.get("paramProName").toString()
  var tempSelDay = pageParam.get("paramSelDay").toString()
  var vSelDay = if (tempSelDay != null && !tempSelDay.trim().equals("")) tempSelDay else ""

  /**Prepare labels and their models*/
  newLink.add(new MSCheckBox("new", VarModel(vNew)))
  openLink.add(new MSCheckBox("open", VarModel(vOpen)))
  inWorkLink.add(new MSCheckBox("inWork", VarModel(vInWork)))
  inPrepLink.add(new MSCheckBox("inPrep", VarModel(vInPrep)))
  closedLink.add(new MSCheckBox("closed", VarModel(vClosed)))

  /** visibility of additional filter img*/
  ms.filterImg = if ((vProName != null && !vProName.isEmpty())  || (vSelDay != null && !vSelDay.isEmpty())) true else false

  /** Add all the AjaxLink's components to the Panel */
  wmc.add(newLink)
  wmc.add(openLink)
  wmc.add(inWorkLink)
  wmc.add(inPrepLink)
  wmc.add(closedLink)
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

}//end of DSDOrdYellowPanel.