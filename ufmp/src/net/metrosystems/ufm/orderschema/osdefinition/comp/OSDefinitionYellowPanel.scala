package net.metrosystems.ufm.orderschema.osdefinition.comp

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings

class OSDefinitionYellowPanel(id: String, var pageParam: PageParameters, mainPage: OSDetailsScreen) extends MSYellowPanel(id) {

  /* Create a modal window component and add it to the Panel */
  log.info("Yellow Panel Page param " + pageParam.toString())  
  /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
  //val modalpanel = new OSDefinitionFilterPanel(modal.getContentId, modal, pageParam, mainPage)
  var isModalEnabled = true
  val modalpanel = new OSDefinitionFilterPanel(modal.getContentId, modal, pageParam, mainPage) {
      override protected def onConfigure() = {
        setEnabled(isModalEnabled)
      } 
  }   
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat

  val yellowPnlForm = new Form("YellowPanelForm")
  this add (yellowPnlForm)
  this.setOutputMarkupId(true)
  yellowPnlForm.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("yellowwmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)

  val puarLink = MSAjaxLink("showModalPuar", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.purArea, target)
    }, (target: AjaxRequestTarget) => {
      log.error("error on call puarLink")
    })
  puarLink.setOutputMarkupId(true)

  val validFromLink = MSAjaxLink("showModalValidFrom", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.validFrom, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call validFrom")      
    })
  validFromLink.setOutputMarkupId(true)

  val groupIDLink = MSAjaxLink("showModalGroupID", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.groupName, target)
    }, 
    (target: AjaxRequestTarget) => {
      log.error("error on call validFrom")
    })
  groupIDLink.setOutputMarkupId(true)

  val groupNameLink = MSAjaxLink("showModalGroupName", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.groupName, target)
    }, 
    (target: AjaxRequestTarget) => {
      log.error("error on call validFrom")
    })
  groupNameLink.setOutputMarkupId(true)
  
  
  /* To display the additional filter image */
  var adlFilterImg = MSAjaxLink("additionalFilter", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.groupName, target)
    })(MSCompSettings(() => mainPage.filterImg))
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
  }

  /* Get the page parameters */
  var vPuar = pageParam.get("paramPUAR").toString()
  var vValidFrom = pageParam.get("paramValidFrom").toString()
  var vGroupId = pageParam.get("paramGroupId").toString()
  var vGroupName = pageParam.get("paramGroupName").toString()
  var vDefId = pageParam.get("paramDefId").toString()
  var vDefRowId =  pageParam.get("paramDefRowId").toString()
  
  var vDefName = pageParam.get("paramDefName").toString() 
  var vDefValidFrom = pageParam.get("paramDefValidFrom").toString()
  var vDefValidTill = pageParam.get("paramDefValidTill").toString()
  var vDefNoHolidayShift = pageParam.get("paramDefNoHolidayShift").toString()
  puarLink.add(new MSLabel("vPuar", VarModel(vPuar)))
  validFromLink.add(new MSLabel("vValidFrom", VarModel(vValidFrom)))
  groupIDLink.add(new MSLabel("vGroupID", VarModel(vGroupId)))
  groupNameLink.add(new MSLabel("vGroupName", VarModel(vGroupName)))

  /**
   * Add all the AjaxLink's components to the Panel
   */
  wmc.add(puarLink)
  wmc.add(validFromLink)
  wmc.add(groupIDLink)
  wmc.add(groupNameLink)
  wmc.add(adlFilterImg)

  yellowPnlForm.add(wmc)

  /* This method is over ridden to set the  width and height of the modal window.
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */
  override def onInitialize() {
    super.onInitialize()
    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(550)
    modal.setInitialHeight(340)
    modal.setContent(modalpanel)
    add(modal)
  } //end of onInitialize
}//end of class