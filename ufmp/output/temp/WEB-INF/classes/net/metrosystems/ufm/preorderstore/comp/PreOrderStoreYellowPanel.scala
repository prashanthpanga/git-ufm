package net.metrosystems.ufm.preorderstore.comp

import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.ufm.preorderstore.PreOrderStoreScreen
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.Component
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel

class PreOrderStoreYellowPanel(id: String, pageParameters: PageParameters, mianScreen: PreOrderStoreScreen) extends MSYellowPanel(id) {

  val paramPuar = pageParameters.get("paramPUAR")
  val paramAssortName = pageParameters.get("paramProName").toString()
  val paramSid = pageParameters.get("paramSID").toString()
  val paramCapturePeriod = pageParameters.get("paramCapturePeriod").toString()
  val paramSalesPeriod = pageParameters.get("paramSalesPeriod").toString()
  val paramSalesDesc = pageParameters.get("paramSalesDesc").toString()

  var isModalEnabled = true
  val modalpanel = new PreOrderStoreFilterPanel(modal.getContentId, modal, pageParameters, mianScreen) {
    override protected def onConfigure() = {
      setEnabled(isModalEnabled)
    }
  }

  /*create a Form component*/
  val yellowPnlForm = new Form("yellowpanelform")
  this.setOutputMarkupId(true)
  yellowPnlForm.setOutputMarkupId(true)
  this add (yellowPnlForm)

  val yellowPnlWMC = new WebMarkupContainer("yellowwmc")
  yellowPnlWMC.setOutputMarkupId(true)
  yellowPnlWMC.setOutputMarkupPlaceholderTag(true)

  /**
   * Create an AjaxLink component for each of the Label components used
   */

  val puarLnk = MSAjaxLink("puarlnk",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.puarcmp, target)
    })

  puarLnk.add(MSLabel("puarlabel", VarModel(paramPuar)))

  val sidLnk = MSAjaxLink("sidlnk",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.sidCmp, target)
    })

  sidLnk.add(MSLabel("sidlabel", VarModel(paramSid)))

  val cpLnk = MSAjaxLink("cplnk",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.capturePeriodCmp, target)
    })

  cpLnk.add(MSLabel("cplabel", VarModel(paramCapturePeriod)))

  val spLnk = MSAjaxLink("splnk",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.salesPeriodCmp, target)
    })

  spLnk.add(MSLabel("splabel", VarModel(paramSalesPeriod)))

  val salesDescLnk = MSAjaxLink("salesDesclnk",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.descriptionCmp, target)
    })

  salesDescLnk.add(MSLabel("salesDesclabel", VarModel(paramSalesDesc)))

  yellowPnlWMC.add(puarLnk)
  yellowPnlWMC.add(sidLnk)
  yellowPnlWMC.add(spLnk)
  yellowPnlWMC.add(cpLnk)
  yellowPnlWMC.add(salesDescLnk)
  yellowPnlForm.add(yellowPnlWMC)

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
    modal.setInitialWidth(500)
    modal.setInitialHeight(300)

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

  /* This method is over ridden to set the  width and height of the modal window.
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */
  override def onInitialize() {
    super.onInitialize()
    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(500)
    modal.setInitialHeight(300)
    modal.setContent(modalpanel)
    add(modal)
  }

}