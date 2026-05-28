package net.metrosystems.ufm.palfactor.comp

import net.metrosystems.base.web.component.panel.MSYellowPanel
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.palfactor.PalFactorScreen
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.DateUtil
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.Component
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.util.UFMLogger.log

class PalFactorYellowPanel(id: String, var pageParam: PageParameters, ms: PalFactorScreen) extends MSYellowPanel(id) {

  /** Create a modal window component and add it to the Panel */
  /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
  //   val modalpanel = new PalFactorFilterPanel(modal.getContentId, modal, pageParam, ms)
  var isModalEnabled = true
  val modalpanel = new PalFactorFilterPanel(modal.getContentId, modal, pageParam, ms) {
      override protected def onConfigure() = {
        setEnabled(isModalEnabled)
      } 
  }   

  /** Create form and wmc */
  val yellowPnlForm = new Form("YellowForm")
  this add (yellowPnlForm)
  this.setOutputMarkupId(true)
  yellowPnlForm.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)

  /** create links, labels and add them to yellow panel at the end*/

  val puarLink = MSAjaxLink("showModalPuar",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.puar, target)
    }, 
    (target: AjaxRequestTarget) => {
      log.error("error on call PUAR")
    })

  puarLink.setOutputMarkupId(true)

  /** create links, labels and add them to yellow panel at the end*/

  val assortmentLink = MSAjaxLink("showModalAssortment",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.assortment, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  
  assortmentLink.setOutputMarkupId(true)

    val artNoLink = MSAjaxLink("showModalArticle",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.artNos, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  artNoLink.setOutputMarkupId(true)
  
  val artVariantLink = MSAjaxLink("showModalVariant",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.artVariant, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  artVariantLink.setOutputMarkupId(true)
  
  val bundleLink = MSAjaxLink("showModalBundle",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.artBundle, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  bundleLink.setOutputMarkupId(true)
  
  val supNoLink = MSAjaxLink("showModalSupplier",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.supNos, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  supNoLink.setOutputMarkupId(true)

  val blockingCodeLink = MSAjaxLink("showModalBC",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.blockingCode, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  blockingCodeLink.setOutputMarkupId(true)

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

    /**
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
  var prmPuar = pageParam.get("paramPUAR").toString()
  var prmAssortment = pageParam.get("paramAssortment").toString()
  var prmArtNos = pageParam.get("paramArtNos").toString()
  var prmArtVariant = pageParam.get("paramArtVariant").toString()
  var prmArtBundle = pageParam.get("paramSupBundle").toString()
  var prmSupNos = pageParam.get("paramSupNos").toString()
  var prmBlockingCode = pageParam.get("paramBlockingCode").toString()
  

  /**Prepare labels and their models*/
  puarLink.add(new MSLabel("puar", VarModel(prmPuar)))
  assortmentLink.add(new MSLabel("assortment", VarModel(prmAssortment)))
  artNoLink.add(new MSLabel("article", VarModel(prmArtNos)))
  artVariantLink.add(new MSLabel("variant", VarModel(prmArtVariant)))
  bundleLink.add(new MSLabel("bundle", VarModel(prmArtBundle)))
  supNoLink.add(new MSLabel("supplier", VarModel(prmSupNos)))
  blockingCodeLink.add(new MSLabel("blockingCode", VarModel(prmBlockingCode)))

   /** Add all the AjaxLink's components to the Panel */
  wmc.add(puarLink)
  wmc.add(assortmentLink)
  wmc.add(artNoLink)
  wmc.add(artVariantLink)
  wmc.add(bundleLink)
  wmc.add(supNoLink)
  wmc.add(blockingCodeLink)

  yellowPnlForm.add(wmc)

  /** This method is over ridden to set the  width and height of the modal window.*/
  override def onInitialize() {
    super.onInitialize()
    /** To set the initial width and height of a filter dialog */
    modal.setInitialWidth(485)
    modal.setInitialHeight(330)
    modal.setContent(modalpanel)
    add(modal)
  } //end of onInitialize

}