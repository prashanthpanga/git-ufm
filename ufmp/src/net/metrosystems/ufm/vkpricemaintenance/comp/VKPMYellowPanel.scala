package net.metrosystems.ufm.vkpricemaintenance.comp

import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.vkpricemaintenance.VKPMScreen
import net.metrosystems.base.web.component.util.MSCompSettings

class VKPMYellowPanel(id: String, var pageParam: PageParameters, ms: VKPMScreen) extends MSYellowPanel(id) {

  var isModalEnabled = true

  val modalpanel = new VKPMFilterPanel(modal.getContentId, modal, pageParam, ms) {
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

  var mLinkPuar = MSAjaxLink("showModalpuar",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.puarcmp, target)
    })

  var mLinkAssort = MSAjaxLink("showModalassort",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.assrtcmp, target)
    })

  var mLinkStGroup = MSAjaxLink("showStoreGoup",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.storeGroups, target)
    })

  var mlinkDcList = MSAjaxLink("showDcList",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.dcList, target)
    })

  /* To display the additional filter image */
  var adlFilterImg = MSAjaxLink("additionalFilter",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.assrtcmp, target)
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

    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(450)
    modal.setInitialHeight(450)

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
  var assort = pageParam.get("paramProName").toString()
  var stGrpName = pageParam.get("paramstoreGroups").toString()
  var vArtNo = pageParam.get("paramartNos").toString()
  var vArtDesc = pageParam.get("paramartDesc").toString()
  var vDcList = pageParam.get("paramDC").toString()

  ms.filterImg = if ((vArtNo != null && vArtNo.trim().size > 0) || (vArtDesc != null && vArtDesc.trim().size > 0)) true else false

  mLinkPuar.add(MSLabel("vpuar", VarModel(puar)))
  mLinkAssort.add(MSLabel("vassort", VarModel(assort)))
  mLinkStGroup.add(MSLabel("vstoreGroup", VarModel(stGrpName)))
  mlinkDcList.add(MSLabel("vDcList", VarModel(vDcList)))
  //mLinkArtNos.add()
  /**
   * Add all the AjaxLink's components to the Panel
   */

  wmc.add(mLinkPuar)
  wmc.add(mLinkAssort)
  wmc.add(mLinkStGroup)
  wmc.add(mlinkDcList)
  wmc.add(adlFilterImg)
  wmc.add(modal)
  yellowPnlForm.add(wmc)

  /* To show and hide the additional filter image in yellow panel */
  def showAdditionalFilterImg(show: Boolean, target: AjaxRequestTarget) {
    ms.filterImg = show
    target.add(wmc)
  }

  /* This method is over ridden to set the  width and height of the modal window.
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */
  override def onInitialize() {
    super.onInitialize()
    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(450)
    modal.setInitialHeight(400)
    modal.setContent(modalpanel)
    add(modal)
  }
  /**
   * Start Form processing via Ajax ... .
   * be sure that all FormComponents are already added to the form!!!
   */
  AjaxFormValidatingBehavior.addToAllFormComponents(yellowPnlForm, "onblur");

}