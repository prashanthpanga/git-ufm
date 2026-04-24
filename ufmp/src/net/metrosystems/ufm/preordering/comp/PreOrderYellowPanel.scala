package net.metrosystems.ufm.preordering.comp

import scala.collection.JavaConversions.asScalaBuffer
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import java.util.Date
import org.apache.wicket.behavior.AttributeAppender
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.ufm.common.util.UFMUtils.{ getGreenBoldAttModifier, getRedBoldAttModifier }
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.component.label.MSLabel
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.preordering.PreOrderingScreen

class PreOrderYellowPanel(id: String, var pageParam: PageParameters, ms: PreOrderingScreen) extends MSYellowPanel(id) {

  var isModalEnabled = true

  def pageParam1: PageParameters=pageParam
  val modalpanel = new PreOrderFilterPanel(modal.getContentId, modal, pageParam1, ms) {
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

  val mLinkPuar = MSAjaxLink("showModalpuar",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.puarcmp, target)
    })

  val mLink1Assrt = MSAjaxLink("showModalassrt",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.assrtcmp, target)
    })

  var mLinkStGroup = MSAjaxLink("showStoreGoup",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.storeGroups1, target)
    })
  var mLinkSalesDateFrom = MSAjaxLink("showModalSalesDateFrom",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.SalesDateValidFromComp, target)
    })
  var mLinkSalesDateTo = MSAjaxLink("showModalSalesDateTo",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.SalesDateValidToComp, target)
    })
  /*var mLinkDDDC = MSAjaxLink("showModalDDDC",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.deliveryDayDC, target)
    })*/
  var mLinkpreStatus = MSAjaxLink("showModalpreStatus",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.flowType1, target)
    })
  var mLinkpreId = MSAjaxLink("showModalpreId",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.execIdComp, target)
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
    modal.setInitialWidth(580)
    modal.setInitialHeight(620)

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

  var vassortment = pageParam.get("asrt").toString;
  var vpuar = pageParam.get("puar")
  var vorderDay = pageParam.get("od")

  val projektID = if (pageParam.get("pid").toString() == "") 0 else pageParam.get("pid").toInt()

  val execId = if (pageParam.get("excId").isNull() ||pageParam.get("excId").toString() == "" ) "" else if (pageParam.get("excId").toInt() == 0) "" else pageParam.get("excId")

  val execId1= if(!pageParam.get("excId").isNull() && ! (pageParam.get("excId").toString() == "" ))pageParam.get("excId").toInt() else 0
  val status = pageParam.get("status").toString()

  val paramSalesDayFrom = (pageParam.get("paramSalesDayFrom").toString)
  val paramSalesDayTo = (pageParam.get("paramSalesDayTo").toString)
  val paramStoreCaptureFrom = (pageParam.get("paramStoreCaptureFrom").toString)
  val paramStoreCaptureTo = (pageParam.get("paramStoreCaptureTo").toString)

  var vdeliveryDaySID = paramSalesDayFrom
  var vdeliveryDayDC = paramSalesDayTo

  var vsupp = pageParam.get("supp").toString()
  var stGrpName = pageParam.get("stgrpname").toString()

  /**
   * Create label components, associate models and add the components to the
   * concerned AjaxLink component
   */
  mLinkPuar.add(MSLabel("vpuar", VarModel(vpuar)))
  mLink1Assrt.add(MSLabel("vassortment", VarModel(vassortment)))

  mLinkStGroup.add(MSLabel("vstoreGroup", VarModel(stGrpName)))
  mLinkSalesDateFrom.add(MSLabel("vSalesDateFrom", VarModel(paramSalesDayFrom)))
  mLinkSalesDateTo.add(MSLabel("vSalesDateTo", VarModel(paramSalesDayTo)))
  mLinkpreStatus.add(MSLabel("vpreStatus", VarModel(status)))
  mLinkpreId.add(MSLabel("vpreId", VarModel(execId)))

  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], isForExported: Boolean = false): MSLabel[T] = {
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

  /**
   * Add all the AjaxLink's components to the Panel
   */
  wmc.add(mLinkPuar)
  wmc.add(mLink1Assrt)

  wmc.add(mLinkSalesDateFrom)
  wmc.add(mLinkSalesDateTo)

  wmc.add(mLinkpreStatus)
  wmc.add(mLinkpreId)
  wmc.add(mLinkStGroup)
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
    modal.setInitialWidth(580)
    modal.setInitialHeight(620)
    modal.setContent(modalpanel)
    add(modal)
  }
  /**
   * Start Form processing via Ajax ... .
   * be sure that all FormComponents are already added to the form!!!
   */
  AjaxFormValidatingBehavior.addToAllFormComponents(yellowPnlForm, "onblur");
} // end of SAYellowPanel  class 

