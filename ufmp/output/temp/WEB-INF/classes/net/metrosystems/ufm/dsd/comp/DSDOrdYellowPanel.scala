package net.metrosystems.ufm.dsd.comp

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

class DSDOrdYellowPanel(id: String, var pageParam: PageParameters, ms: DSDOrdScreen) extends MSYellowPanel(id) {

  /** Create a modal window component and add it to the Panel */
   /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
  // val modalpanel = new DSDOrdFilterPanel(modal.getContentId, modal, pageParam, ms)  
  var isModalEnabled = true
  val modalpanel = new DSDOrdFilterPanel(modal.getContentId, modal, pageParam, ms) {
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

  /** container for Order number */
  val ordNoWmc = new WebMarkupContainer("ordNoWmc") {
    override protected def onConfigure() = {
      //setVisibilityAllowed(showLink)
    }
  } //end of order link wmc def  
  ordNoWmc.setOutputMarkupId(true)
  ordNoWmc.setOutputMarkupPlaceholderTag(true)

  /** create links, labels and add them to yellow panel at the end*/

  val puarLink = MSAjaxLink("showModelPuar", 
      (target: AjaxRequestTarget) => {
      openModal(modalpanel.puar, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call PUAR")
    })
  puarLink.setOutputMarkupId(true)

  val slLink = MSAjaxLink("showModalSL",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.sl, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call SL")
    })
  slLink.setOutputMarkupId(true)

  val sidLink = MSAjaxLink("showModalSid", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.sidWithName, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call SID")
    })
  sidLink.setOutputMarkupId(true)

  val storeNmeLink = MSAjaxLink("showModalSidName", 
     (target: AjaxRequestTarget) => {
      openModal(modalpanel.sidWithName, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call Store Name")
    })
  storeNmeLink.setOutputMarkupId(true)

  val supLink = MSAjaxLink("showModalSup", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.supSrchForm.supNo, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call Supplier")
    })
  supLink.setOutputMarkupId(true)

  val supNameLink = MSAjaxLink("showModalSupName", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.supSrchForm.supName, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call Supplier Name")
    })
  supNameLink.setOutputMarkupId(true)

  val delDayLink = MSAjaxLink("showModalDelDay", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.delDay, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call DeliveryDay")
    })
  delDayLink.setOutputMarkupId(true)

  /* To display the additional filter image */
  var adlFilterImg = MSAjaxLink("additionalFilter", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.orderNo, target)
    },
    (target: AjaxRequestTarget) => {})(MSCompSettings(() => ms.filterImg))
  adlFilterImg.setOutputMarkupId(true)
  adlFilterImg.setOutputMarkupPlaceholderTag(true)

  var orderNoLink = MSAjaxLink("showModalOrdNo", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.orderNo, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call order no")
    })(MSCompSettings(()=>showLink))
  orderNoLink.setOutputMarkupId(true)
  orderNoLink.setOutputMarkupPlaceholderTag(true)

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
    modalpanel.supSrchForm.clearSupBlock(target)
    modal.show(target)
  } //end openModal

  /** Get the page parameters */
  var vPuar = pageParam.get("paramPUAR").toString()
  var vSL = pageParam.get("paramSL").toString()
  var vSid = pageParam.get("paramSid").toString()
  /**Trim the store name up to 20 characters */
  var vSidName = trimStName(pageParam.get("paramSidName").toString())
   if(vSid.toInt == 0) { vSid = ""; vSidName = "" }
  //var vOrderDay = pageParam.get("paramOrderDay").toString()
  // log.debug("order  date:" +vOrderDay )
  var tempDelDay = pageParam.getValues("paramDelDay").head.toString()
  var vDelDay = ""
  vDelDay = if (tempDelDay == null || tempDelDay.trim().equals("")) DateUtil.formatDate(DateUtil.today) else tempDelDay
  //Only checking point of view
  log.debug("Delivery date:" + vDelDay)

  var vSupNo = pageParam.get("paramSupNo").toString()
  var vSupName = pageParam.get("paramSupName").toString()
  var vOrdNo = pageParam.get("paramOrdNoInCondition").toString()
  var vArtNos = pageParam.get("paramArtNos").toString()
  var vArtDesc = pageParam.get("paramArtDesc").toString()
 
  /** Sets the order number in the yellow panel */
  def setOrderNo() = {
    vOrdNo = pageParam.get("paramOrdNoInCondition").toString()
    if (vOrdNo != null) { modalpanel.filterEnty.orderNo_=(vOrdNo); showLink = true }
    log.debug("Order no in yellow panel : " + vOrdNo)
  } //end of setOrderNo

  /**clears the yellow panel mandatory data when user enters the order no that does not exist*/
  def clearData() = {
    vPuar = pageParam.get("paramPUAR").toString();modalpanel.filterEnty.puar_=(vPuar.toInt)
    vSL = pageParam.get("paramSL").toString();modalpanel.filterEnty.sl_=(vSL.toInt)
    vSid = pageParam.get("paramSid").toString();modalpanel.filterEnty.sid_=(vSid.toInt)
    vSidName = trimStName(pageParam.get("paramSidName").toString());;modalpanel.filterEnty.sidName_=(vSidName)
    vSupNo = pageParam.get("paramSupNo").toString();modalpanel.filterEnty.supNo_=(vSupNo)
    vSupName = pageParam.get("paramSupName").toString();modalpanel.filterEnty.supName_=(vSupName)
    vDelDay = pageParam.get("paramDelDay").toString();modalpanel.filterEnty.delDay_=(DateUtil.getDate(vDelDay))
    vArtNos = pageParam.get("paramArtNos").toString();modalpanel.filterEnty.artNos_=(vArtNos)
    vArtDesc = pageParam.get("paramArtDesc").toString();modalpanel.filterEnty.artDesc_=(vArtDesc)
  } //end of clearData

  /**Prepare labels and their models*/
  puarLink.add(new MSLabel("puar", VarModel(vPuar)))
  slLink.add(new MSLabel("sl", VarModel(vSL)))
  sidLink.add(new MSLabel("sid", VarModel(vSid)))
  storeNmeLink.add(new MSLabel("sidName", VarModel(vSidName)))
  supLink.add(new MSLabel("supNo", VarModel(vSupNo)))
  supNameLink.add(new MSLabel("supName", VarModel(vSupName)))
  delDayLink.add(new MSLabel("delday", VarModel(vDelDay)))
  orderNoLink.add(new MSLabel("orderNo", VarModel(vOrdNo)))

  /*  val sidName = new MSLabel("sidName", VarModel(vSidName))
  	sidName.setOutputMarkupId(true)
  	sidName.setOutputMarkupPlaceholderTag(true)*/

  def trimStName(name: String) = if (name != null && name.length() > 20) name.substring(0, 20) else name

  /** visibility of additional filter img*/
  //(vOrdNo != null && vOrdNo.trim().size > 0) ||
  ms.filterImg = if ((vArtNos != null && vArtNos.trim().size > 0) || (vArtDesc != null && vArtDesc.trim().size > 0)) true else false

  /** Add all the AjaxLink's components to the Panel */
  wmc.add(puarLink)
  wmc.add(slLink)
  wmc.add(sidLink)
  wmc.add(storeNmeLink)
  wmc.add(supLink)
  wmc.add(supNameLink)
  wmc.add(delDayLink)
  wmc.add(adlFilterImg)
  ordNoWmc.add(orderNoLink)
  wmc.add(ordNoWmc)

  yellowPnlForm.add(wmc)

  /** This method is over ridden to set the  width and height of the modal window.*/
  override def onInitialize() {
    super.onInitialize()
    /** To set the initial width and height of a filter dialog */
    modal.setInitialWidth(550)
    modal.setInitialHeight(500)
    modal.setContent(modalpanel)
    add(modal)
  } //end of onInitialize

}//end of DSDOrdYellowPanel.