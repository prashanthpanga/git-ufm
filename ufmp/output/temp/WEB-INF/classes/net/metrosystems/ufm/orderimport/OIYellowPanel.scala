package net.metrosystems.ufm.orderimport 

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
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer

/**
 * A panel component whcih holds all the comopnets and operations related to order maintenance yellow panel.
 */
class OIYellowPanel(id: String, var pageParam: PageParameters, ms: OIScreen) extends MSYellowPanel(id) {

  /* Create a modal window component and add it to the Panel */
  val modalpanel = new OIFilterPanel(modal.getContentId, modal, pageParam, ms)
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat

  val yellowPnlForm = new Form("YellowForm")
  this add (yellowPnlForm)
  this.setOutputMarkupId(true)
  yellowPnlForm.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  
  val puarLink = MSAjaxLink("showModelPuar",
    (target: AjaxRequestTarget) => { 
      openModal(modalpanel.puar, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call puarLink")
    })
  puarLink.setOutputMarkupId(true)
  
//  val assortmentLink = new MSAjaxLink("showModalAssortment") {
//    def onClick(target: AjaxRequestTarget) {
//      openModal(modalpanel.assortment, target)
//    }
//    def onError(target: AjaxRequestTarget) {
//      log.error("error on call assortmentLink")
//    }
//  }
//  assortmentLink.setOutputMarkupId(true)
  
  val orderDayLink = MSAjaxLink("showModalOrderDay",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.ordDay, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call orderDayLink")
    })
  
  orderDayLink.setOutputMarkupId(true)

  
  val doAddlFilterFunc = (target: AjaxRequestTarget) => {
    //openModal(modalpanel.ordNos, target)
  }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
  
  /* To display the additional filter image */
  var adlFilterImg = MSAjaxLink("additionalFilter", doAddlFilterFunc, doErrorFunc)(MSCompSettings(() => ms.filterImg, () => true))
  adlFilterImg.setOutputMarkupId(true)
  adlFilterImg.setOutputMarkupPlaceholderTag(true)

  /* To show and hide the additional filter image in yellow panel */
  def showAdditionalFilterImg(show: Boolean, target: AjaxRequestTarget) {
    //ms.filterImg = show
    target.add(wmc)
  }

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
    //modalpanel.doCriteriaOperations()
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
  var vAssortment = pageParam.get("paramAssortment").toString()
  var vOrderDay = pageParam.get("paramOrderDay").toString()
  
  
  puarLink.add(new MSLabel("puar", VarModel(vPuar)))
  //assortmentLink.add(new MSLabel("assortment", VarModel(vAssortment)))
  orderDayLink.add(new MSLabel("ordday", VarModel(vOrderDay)))

  
  /* Add all the AjaxLink's components to the Panel */
  wmc.add(puarLink)
 // wmc.add(assortmentLink)
  wmc.add(orderDayLink)
  wmc.add(adlFilterImg)

  yellowPnlForm.add(wmc)
  

  /* This method is over ridden to set the  width and height of the modal window.*/
  override def onInitialize() {
    super.onInitialize()
    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(620)
    modal.setInitialHeight(299)
    modal.setContent(modalpanel)
    add(modal)
  }
}//end of class.