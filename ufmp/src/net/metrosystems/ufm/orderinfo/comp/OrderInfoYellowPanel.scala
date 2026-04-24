package net.metrosystems.ufm.orderinfo.comp

import net.metrosystems.base.web.component.panel.MSYellowPanel
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.orderinfo.OrderInfoScreen
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger.log

class OrderInfoYellowPanel(id: String, pageParam: PageParameters, mainScreen: OrderInfoScreen) extends MSYellowPanel(id) {

  /** Create a modal window component and add it to the Panel */
  /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
  //  val modalpanel = new PMFilterPanel(modal.getContentId, modal, pageParam, ms) 
  var isModalEnabled = true
  val modalpanel = new OrderInfoFilterPanel(modal.getContentId, modal, pageParam, mainScreen) {
    override protected def onConfigure() = {
      setEnabled(isModalEnabled)
    }
  }

  val form = new Form("YellowForm")

  this.add(form)
  this.setOutputMarkupId(true)
  form.setOutputMarkupId(true)
  val wmc = new WebMarkupContainer("wmc")
  form.add(wmc)
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)

  val artNoLink = MSAjaxLink("showModalArtNo",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.artNrForm, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call artNrForm")
    })
  artNoLink.setOutputMarkupId(true)

  val subsysNoLink = MSAjaxLink("showModalSubsys",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.subArtNrForm, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call subArtNrForm")
    })
  subsysNoLink.setOutputMarkupId(true)

  val orderDayLink = MSAjaxLink("showModalOrderDay",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.orderDayForm, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call orderDayForm")
    })
  orderDayLink.setOutputMarkupId(true)

  val delDayFromLink = MSAjaxLink("showModalDelDayFrom",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.delDayFromForm, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call delDayFromForm")
    })
  delDayFromLink.setOutputMarkupId(true)

  val SNoLink = MSAjaxLink("showModelSNo",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.supNrForm, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call SNoLink")
    })
  SNoLink.setOutputMarkupId(true)

  val DCLink = MSAjaxLink("showModelDC",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.dcForm, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call dcForm")
    })
  DCLink.setOutputMarkupId(true)

  val storeIdLink = MSAjaxLink("showModelSId",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.storeID, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call dcForm")
    })
  storeIdLink.setOutputMarkupId(true)
  def openModal(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)

    /**
     * The Reason for:
     *    target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */

    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.setInitialWidth(620)
    modal.setInitialHeight(925)
    modal.show(target)
  } //end openModal

  wmc add artNoLink
  wmc add subsysNoLink
  wmc add orderDayLink
  wmc add delDayFromLink
  wmc add DCLink
  wmc add storeIdLink
  wmc add SNoLink

  val orderDay = pageParam.get("paramOrderDay")
  val orderDayUntil = pageParam.get("paramOrderDayUntil")
  val delDayFrom = pageParam.get("paramDelDayFrom")
  val delDayUntil = pageParam.get("paramDelDayUntil")
  var dc = pageParam.get("paramDC").toString()
  var artnr = pageParam.get("paramArtNr").toString()
  var SubArtNr = pageParam.get("paramSubArtNr").toString()
  var supNr = pageParam.get("paramSupplier").toString()
  var storeId = pageParam.get("paramStores").toString()
  if (!pageParam.get("paramArtNr").isNull() && !pageParam.get("paramArtNr").equals("")) {
    artnr = getAllValues(pageParam.get("paramArtNr").toString())
  }
  if (!pageParam.get("paramSubArtNr").isNull() && !pageParam.get("paramSubArtNr").equals("")) {
    SubArtNr = getAllValues(pageParam.get("paramSubArtNr").toString())
  }
  if (!pageParam.get("paramSupplier").isNull() && !pageParam.get("paramSupplier").equals("")) {
    supNr = getAllValues(pageParam.get("paramSupplier").toString())
  }
  if (!pageParam.get("paramStores").isNull() && !pageParam.get("paramStores").equals("")) {
    storeId = getAllValues(pageParam.get("paramStores").toString())
  }
  if (!pageParam.get("paramDC").isNull() && !pageParam.get("paramDC").equals("")) {
    dc = getAllValues(pageParam.get("paramDC").toString())
  }
  /** visibility of additional filter img*/

  var vDeliveryDay = {
    if (delDayFrom != null && !delDayFrom.isEmpty()) {
      if (delDayUntil != null && !delDayUntil.isEmpty())
        delDayFrom + " - " + delDayUntil
      else delDayFrom
    } else
      delDayUntil
  }
  var vOrderDay = {
    if (orderDay != null && !orderDay.isEmpty()) {
      if (orderDayUntil != null && !orderDayUntil.isEmpty())
        orderDayUntil + " - " + orderDay
      else orderDay
    } else
      orderDayUntil
  }
  def getAllValues(param: String): String = {
    var result = " "
    if (param.contains(",")) {
      if (param.split(",").length > 3) {
        result = "several"
      } else result = param
    } else result = param
    result
  }
  val artNoLabel = MSLabel("artNo", VarModel(artnr))
  val subsysLabel = MSLabel("subsys", VarModel(SubArtNr))
  val orderDayLabel = MSLabel("orderDay", VarModel(vOrderDay))
  val delDayFromLabel = MSLabel("delDayFrom", VarModel(vDeliveryDay))
  val dcLabel = MSLabel("DC", VarModel(dc))
  val storeLabel = MSLabel("storeId", VarModel(storeId))
  val sNoLabel = MSLabel("SNo", VarModel(supNr))

  artNoLink add artNoLabel
  subsysNoLink add subsysLabel
  orderDayLink add orderDayLabel
  delDayFromLink add delDayFromLabel
  DCLink add dcLabel
  SNoLink add sNoLabel
  storeIdLink add storeLabel

}