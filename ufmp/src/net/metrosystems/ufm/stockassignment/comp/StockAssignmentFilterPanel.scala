package net.metrosystems.ufm.stockassignment.comp

import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form._
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.label.MSLabel
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.datetime.markup.html.basic.DateLabel
import org.apache.wicket.model.{ Model, ResourceModel }
import org.apache.wicket.Component
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.model.IModel
import net.metrosystems.ufm.common.util.UFMUtils.{getGreenBoldAttModifier, getRedBoldAttModifier}
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.checkbox.MSCheckBox

class StockAssignmentFilterPanel(id: String, var pageParam: PageParameters, mainPage: StockAssignmentScreen) extends MSYellowPanel(id) {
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
  var mLink1Assrt = MSAjaxLink("showModalassrt",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.assrtcmp, target)
    },
    (target: AjaxRequestTarget) => {})
  
  var mLinkPuar = MSAjaxLink("showModalpuar",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.assrtcmp, target)
    },
    (target: AjaxRequestTarget) => {})
  
  var mLinkDc = MSAjaxLink("showModaldc",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.dc, target)
    },
    (target: AjaxRequestTarget) => {})
    
  var mLinkExpDcs = MSAjaxLink("showModalExpDcs",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.dc, target)
    })
    
  var mLinkUnExpDcs = MSAjaxLink("showModalUnExpDcs",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.dc, target)
    })
    
  var mLinkOrdDay = MSAjaxLink("showModalOrderDay",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.orderDay, target)
    },
    (target: AjaxRequestTarget) => {})
    
  var mLinkDDSID = MSAjaxLink("showModalDDSID",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.deliveryDaySID, target)
    },
    (target: AjaxRequestTarget) => {})
  
  var mLinkCTime = MSAjaxLink("showModalCTime",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.cutOffTime, target)
    },
    (target: AjaxRequestTarget) => {})
  
  var mLinkAQty = MSAjaxLink("showModalArtWQty",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.artWithQuant, target)
    },
    (target: AjaxRequestTarget) => {})
  
  var mLinkSQty = MSAjaxLink("showModalStrWQty",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.storesWithQuant, target)
    },
    (target: AjaxRequestTarget) => {})
    
    val isAutoExpSettings = MSCompSettings (() => true, () => false)
    val isAutoExp = MSCheckBox("isAutoExp", VarModel(mainPage.isAutoExpAllowed))(isAutoExpSettings)
    isAutoExp.setOutputMarkupId(true)
    
    val pushThroughSettings = MSCompSettings (() => true, () => false)
    val pushThrough = MSCheckBox("pushThrough", VarModel(mainPage.pushthrough))(pushThroughSettings)
    pushThrough.setOutputMarkupId(true)
  
  var mLinkQGyp = MSAjaxLink("showModalQtyGap",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.quantityGap, target)
    },
    (target: AjaxRequestTarget) => {})

  /* To display the additional filter image */
  var adlFilterImg = (MSAjaxLink("additionalFilter",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.assrtcmp, target)
    },
    (target: AjaxRequestTarget) =>  {}) (MSCompSettings(() =>  mainPage.filterImg)))
    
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
    modal.setInitialWidth(550)
    modal.setInitialHeight(580)

    /*
     * The Reason for:
     * 		target.append.....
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
  var vassortment = pageParam.get("asrt")
  var vpuar = pageParam.get("paramPUAR")
  var vorderDay = pageParam.get("od")
  var vdeliveryDaySID = pageParam.get("ddsid")
  var vdeliveryDayDC = pageParam.get("dddc")
  var vcutOffTime = pageParam.get("cut")
  var vartWithQuant = pageParam.get("awq").toBoolean
  var vstoresWithQuant = pageParam.get("swq").toBoolean
  var vquantityGap = pageParam.get("qg")
  var vdc = pageParam.get("dc")
  var vexpDcs = mainPage.getExportedDCs // "42489, 42489"
  val expDcsModel = VarModel(vexpDcs, vexpDcs_=)
  var vUnExpDcs = mainPage.getUnExportedDCs
  val unExpDcsModel = VarModel(vUnExpDcs, vUnExpDcs_=)

  /**
   * Create label components, associate models and add the components to the
   * concerned AjaxLink component
   */
  mLink1Assrt.add(new MSLabel("vassortment", VarModel(vassortment)))
  mLinkPuar.add(new MSLabel("vpuar", VarModel(vpuar)))
  mLinkOrdDay.add(new MSLabel("vorderDay", VarModel(vorderDay)))
  mLinkDDSID.add(new MSLabel("vdeliveryDaySID", VarModel(vdeliveryDaySID)))
  mLinkCTime.add(new MSLabel("vcutOffTime", VarModel(vcutOffTime)))
  mLinkAQty.add(new CheckBox("vartWithQuant", VarModel(vartWithQuant)))
  mLinkSQty.add(new CheckBox("vstoresWithQuant", VarModel(vstoresWithQuant)))
  mLinkQGyp.add(new MSLabel("vquantityGap", VarModel(vquantityGap)))
  mLinkDc.add(new MSLabel("vdc", VarModel(vdc)))
  mLinkExpDcs.add(getMSLabel("vExpDcs", expDcsModel))
  mLinkUnExpDcs.add(getMSLabel("vUnExpDcs", unExpDcsModel, true))
  
  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], isForExported:Boolean = false): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = {
        super.onConfigure()
        isForExported match {
          case true  => this.add(getRedBoldAttModifier())
          case false => this.add(getGreenBoldAttModifier())
        }
      }
    }
    msLbl
  } //getMSLabel 

  /**
   *  Create a modal window component and add it to the Panel
   */
 
  /* In order to address the QC:17076,22333,24706 - Disable modal window to prevent multiple clicks*/
   // val modalpanel = new StockAssignmentSetFilter(modal.getContentId, modal, pageParam, mainPage)
  var isModalEnabled = true
  val modalpanel = new StockAssignmentSetFilter(modal.getContentId, modal, pageParam, mainPage){
      override protected def onConfigure() = {
        setEnabled(isModalEnabled)
      } 
  }
  
  modal.setContent(modalpanel)
  modal.setTitle(new ResourceModel("lModalTitle"))
  modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {}
  })
  
  def setExportedDcs(expDcs: String) = expDcsModel.setObject(expDcs)
  def setUnExportedDcs(unExpDcs: String) = unExpDcsModel.setObject(unExpDcs)

  /**
   * Add all the AjaxLink's components to the Panel
   */
  wmc.add(mLink1Assrt)
  wmc.add(mLinkPuar)
  wmc.add(mLinkDc)
  wmc.add(mLinkExpDcs)
  wmc.add(mLinkUnExpDcs)
  wmc.add(mLinkOrdDay)
  wmc.add(mLinkDDSID)
  wmc.add(mLinkCTime)
  wmc.add(mLinkAQty)
  wmc.add(mLinkSQty)
  wmc.add(mLinkQGyp)
  wmc.add(adlFilterImg)
  wmc.add(isAutoExp)
  wmc.add(pushThrough)
  wmc.add(modal)
  yellowPnlForm.add(wmc)

  /* To show and hide the additional filter image in yellow panel */
  def showAdditionalFilterImg(show: Boolean, target: AjaxRequestTarget) {
    mainPage.filterImg = show
    target.add(wmc)
  }

  /* This method is over ridden to set the  width and height of the modal window.
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */
  override def onInitialize() {
    super.onInitialize()
    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(550)
    modal.setInitialHeight(570)
    modal.setContent(modalpanel)
    //    add(new F7Behavior(f7CallbackFN))  
    //    add(new F8Behavior(modalpanel.onExecute))
    add(modal)
  }
}//end of class