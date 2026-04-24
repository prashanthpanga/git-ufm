package net.metrosystems.ufm.multisupplierassign.comp

import net.metrosystems.base.web.component.panel.MSYellowPanel
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.multisupplierassign.comp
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
import net.metrosystems.ufm.multisupplierassign.MultiSupplierAssignScreen


class MultiSupplierAssignYellowPanel(id: String, var pageParam: PageParameters, ms: MultiSupplierAssignScreen) extends MSYellowPanel(id) {

  /** Create a modal window component and add it to the Panel */
 
  
  var isModalEnabled = true
  val modalpanel = new MultiSupplierAssignFilterPanel(modal.getContentId, modal, pageParam, ms) {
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
      openModal(modalpanel.artNo, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  artNoLink.setOutputMarkupId(true)
  
  val dcNumLink = MSAjaxLink("showModaldcNum",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.dcNo, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  dcNumLink.setOutputMarkupId(true)
  
 /*val withMultiSuppsLink = MSAjaxLink("showMultiSupps",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.multiSupplierCheck, target)
    }, 
    (target: AjaxRequestTarget) => {
      log.error("error on call PUAR")
    })

  withMultiSuppsLink.setOutputMarkupId(true)
  
  val onlyZerosLink = MSAjaxLink("showOnlyZeros",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.zeroQtyCheck, target)
    }, 
    (target: AjaxRequestTarget) => {
      log.error("error on call PUAR")
    })

  onlyZerosLink.setOutputMarkupId(true)*/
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
  var prmArtDcNum = pageParam.get("paramDcNo").toString()
  var prmArtDesc = pageParam.get("paramArtDesc").toString()
 // var prmMultiSupps = pageParam.get("paramArtDesc").toString()
//  var prmOnlyZeros = pageParam.get("paramArtDesc").toString()
  
 
  /**Prepare labels and their models*/
  puarLink.add(new MSLabel("puar", VarModel(prmPuar)))
  assortmentLink.add(new MSLabel("assortment", VarModel(prmAssortment)))
  artNoLink.add(new MSLabel("article", VarModel(prmArtNos)))
  dcNumLink.add(new MSLabel("dcNum", VarModel(prmArtDcNum)))
 // withMultiSuppsLink.add(new MSLabel("multiSupps", VarModel(prmArtNos)))
 // onlyZerosLink.add(new MSLabel("onlyZeros", VarModel(prmArtDcNum)))
  
 
   /** Add all the AjaxLink's components to the Panel */
  wmc.add(puarLink)
  wmc.add(assortmentLink)
  wmc.add(artNoLink)
  wmc.add(dcNumLink)
 
  yellowPnlForm.add(wmc)

  /** This method is over ridden to set the  width and height of the modal window.*/
  override def onInitialize() {
    super.onInitialize()
    /** To set the initial width and height of a filter dialog */
    modal.setInitialWidth(485)
    modal.setInitialHeight(430)
    modal.setContent(modalpanel)
    add(modal)
  } //end of onInitialize

}