package net.metrosystems.ufm.stockmovement.comp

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
import net.metrosystems.ufm.stockmovement.StockMovementScreen
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.checkbox.MSCheckBox

class StockMovementYellowPanel(id: String, var pageParam: PageParameters, mainPage: StockMovementScreen) extends MSYellowPanel(id) {

  /** Create a modal window component and add it to the Panel */
  val modalpanel = new StockMovementFilterPanel(modal.getContentId, modal, pageParam, mainPage)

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
  val dcListModalLink = MSAjaxLink("showModalDC",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.dcList, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call sl modallink")
    })
  dcListModalLink.setOutputMarkupId(true)

  /** Create link for Order date*/
  val artNrModalLink = MSAjaxLink("showModalArtNr",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.artNr, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call order day modallink")
    })
  artNrModalLink.setOutputMarkupId(true)

  /** Create link for Order date*/
  val subSysNrModalLink = MSAjaxLink("showModalSubSysNr",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.subSysNr, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call order day modallink")
    })
  subSysNrModalLink.setOutputMarkupId(true)

  /** Create link for Order date*/
  val ordDayModalLink = MSAjaxLink("showModalValidPeriod",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.ordDay, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call order day modallink")
    })
  ordDayModalLink.setOutputMarkupId(true)
  


  /** Create link for Order date*/
  /*val ordTypeModalLink = MSAjaxLink("showModalOrdType",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.ordTypeListCmp, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call order day modallink")
    })
  ordTypeModalLink.setOutputMarkupId(true)*/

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
  val dcList = pageParam.get("paramDcList").toString
  var vArtNr = pageParam.get("paramArtNr").toString
  val vSubSysNr = pageParam.get("paramSubSysNr").toString
  val vOrdType = pageParam.get("paramOrdType").toString
  pageParam.set("isFromFilter", "true")

  val isFromFilter = pageParam.get("isFromfilter").toString
  var vOrderDay = ""

  if (isFromFilter != null && isFromFilter.equals("true")) {
    vOrderDay = pageParam.get("paramFromDay").toString
  } else {
    vOrderDay = dateFormat format DateUtil.today
  }
  var vUntilDay = ""
  if (isFromFilter != null && isFromFilter.equals("true")) {
    vUntilDay = pageParam.get("paramUntilDay").toString
  } else {
    vUntilDay = dateFormat format DateUtil.today
  }

  var vDeliveryDay = {
    if (vOrderDay != null && !vOrderDay.isEmpty()) {
      if (vUntilDay != null && !vUntilDay.isEmpty())
        (vOrderDay + "-" + vUntilDay)
      else vOrderDay
    } else
      vUntilDay
  }

  puarModalLink.add(MSLabel("vPuar", VarModel(vPuar)))
  dcListModalLink.add(MSLabel("vDCList", VarModel(dcList)))
  artNrModalLink.add(MSLabel("vArtNr", VarModel(vArtNr)))
  subSysNrModalLink.add(MSLabel("vSubSysNr", VarModel(vSubSysNr)))
  ordDayModalLink.add(MSLabel("vValidityPeriod", VarModel(vDeliveryDay)))
  //ordTypeModalLink.add(MSLabel("vOrdType", VarModel(vOrdType)))

  /**
   * Add all the AjaxLink's components to the Panel
   */
  wmc.add(puarModalLink)
  wmc.add(dcListModalLink)
  wmc.add(artNrModalLink)
  wmc.add(subSysNrModalLink)
  wmc.add(ordDayModalLink)
  yellowPnlForm.add(wmc)

  /**
   * This method is over ridden to set the  width and height of the modal window.
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */
  override def onInitialize() {
    super.onInitialize()
    /** To set the initial width and height of a filter dialog */
    modal.setInitialWidth(550)
    modal.setInitialHeight(520)
    /** To set the content of the filter dialog*/
    modal.setContent(modalpanel)
    add(modal)
  }

}