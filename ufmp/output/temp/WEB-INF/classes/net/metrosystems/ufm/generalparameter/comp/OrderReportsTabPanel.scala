package net.metrosystems.ufm.generalparameter.comp

import scala.annotation.serializable

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.{AjaxFormComponentUpdatingBehavior, AjaxFormValidatingBehavior}
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.{Form, TextArea}
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.IModel
import org.apache.wicket.validation.validator.StringValidator

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.ufm.generalparameter.entity.{OrderReportsEntity, OrderReportsTabGlue}

import org.apache.wicket.AttributeModifier

object OrderReportsTabPanel {
  def apply(id: String, isAdmin: Boolean, parent: GeneralParameter) = {
    new OrderReportsTabPanel(id, isAdmin, parent)
  }
}

/**
 * OrderReportsTabPanel Companion class, which holds all the components
 * related to OrderReports parameters.
 */
@serializable
class OrderReportsTabPanel(id: String, isAdmin: Boolean, parent: GeneralParameter) extends Panel(id) with ButtonAction {
  val validate = new Validate(parent)
  val orGlue = new OrderReportsTabGlue()

  /* SteeringParameter model object */
  var orEntity = getEntityData
  log.debug("Initial data is loaded successfully")

  val orderReportsForm = new Form("OrderReportsTabForm")
  this add (orderReportsForm)
  orderReportsForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  orderReportsForm.add(mainwmc)

  /* QC_16683 fix*/
 val ajaxFunctSetButtonPanel = (target: AjaxRequestTarget) => { parent.buttonPanel.setBtnEnabled(true, target) }
  var b = true
		  					
  val cbConSunForLTCorr = MSAjaxCheckBox("ConsiderationOfSundayForLeadtimeCorrection",
    VarModel(orEntity.considerSundayForLeadtimeCorrection, orEntity.considerSundayForLeadtimeCorrection_=),
    ajaxFunctSetButtonPanel, mainwmc)
  val cbTPrintOnLocalAndEng = MSAjaxCheckBox("TitlePrintOnLocaeAndEnglishLanguage", VarModel(orEntity.titlePrintOnLocalAndEnglish, orEntity.titlePrintOnLocalAndEnglish_=),
    ajaxFunctSetButtonPanel, mainwmc)
  val cbPrintForeignCurr = MSAjaxCheckBox("PrintForeignCorrency", VarModel(orEntity.printForeignCorrency, orEntity.printForeignCorrency_=),
    ajaxFunctSetButtonPanel, mainwmc)
  val cbPriceOnOrders = MSAjaxCheckBox("PriceOnOrders", VarModel(orEntity.priceOnOrders, orEntity.priceOnOrders_=), 
      ajaxFunctSetButtonPanel, mainwmc)
  val cbPrintTotalOrderValue = MSAjaxCheckBox("PrintTotalOrderValue", VarModel(orEntity.printTotalOrderValue, orEntity.printTotalOrderValue_=),
      ajaxFunctSetButtonPanel, mainwmc)


  val tbCorrLeadtimeBBXDOrder = MSRichGenTextField("CorrectionLeadTimeForBBXD", VarModel(orEntity.correctionLeadtimeBBXDOrder, orEntity.correctionLeadtimeBBXDOrder_=, (s: String) => Option(s.toInt)))
  tbCorrLeadtimeBBXDOrder setOutputMarkupId true
  mainwmc.add(tbCorrLeadtimeBBXDOrder)
  tbCorrLeadtimeBBXDOrder.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
    def onUpdate(target: AjaxRequestTarget) {
      parent.buttonPanel.setBtnEnabled(true, target) // To enable the buttons 
    }
  })

  val taOrderCommentField: TextArea[String] = getTextArea(mainwmc, "OrderCommentField", VarModel(orEntity.orderCommentField, orEntity.orderCommentField_=))
  val taOrderCommentFieldForForeign: TextArea[String] = getTextArea(mainwmc, "orderCommentFieldForForeign", VarModel(orEntity.orderCommentFieldForForeign, orEntity.orderCommentFieldForForeign_=)) 
  val taEmailLOV: TextArea[String] = getTextArea(mainwmc, "EmailLOV", VarModel(orEntity.emailLOV, orEntity.emailLOV_=))
taOrderCommentField.add(new AttributeModifier("class", "orderCommentID"))
taOrderCommentFieldForForeign.add(new AttributeModifier("class", "orderCommentIDForEng"))
  /**
   * To create the AjaxCheckBox component add it to the given container.
   */
  // 	OLD  - use now MSAjaxCheckBox
  //	def getAjaxCheckBox[Boolean](container: WebMarkupContainer, wid: String, model: IModel[java.lang.Boolean]): AjaxCheckBox = {
  //		val cbAjax: AjaxCheckBox = new AjaxCheckBox(wid, model) {
  //			override protected def onUpdate(target: AjaxRequestTarget) = {}			
  //			this.add(new AjaxEventBehavior("onclick") {
  //		    def onEvent(target: AjaxRequestTarget) {
  //		    	parent.buttonPanel.setBtnEnabled(true, target) // To enable the buttons  		    	 
  //		    }
  //		  })			
  //		}//end of AjaxCheckBox
  //		container.add(cbAjax)
  //		cbAjax
  //	}//end of getAjaxCheckBox

  /**
   * To create the text area component.
   */
  def getTextArea[String](container: WebMarkupContainer, wid: java.lang.String, model: IModel[String]): TextArea[String] = {
    var ta = new TextArea(wid, model)
    //ta setOutputMarkupId true
    container add ta

    ta.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
      def onUpdate(target: AjaxRequestTarget) {
        parent.buttonPanel.setBtnEnabled(true, target) // To enable the buttons 
      }
    })
    ta
  } //end of getTextArea

  /**
   * To update the components based on the value object
   */
  def updateModelValues(newEntity: OrderReportsEntity): Unit = {
    orEntity.considerSundayForLeadtimeCorrection_=(newEntity.considerSundayForLeadtimeCorrection)
    orEntity.titlePrintOnLocalAndEnglish_=(newEntity.titlePrintOnLocalAndEnglish)
    orEntity.printForeignCorrency_=(newEntity.printForeignCorrency)
    orEntity.priceOnOrders_=(newEntity.priceOnOrders)
    orEntity.printTotalOrderValue_=(newEntity.printTotalOrderValue)
    orEntity.correctionLeadtimeBBXDOrder_=(newEntity.correctionLeadtimeBBXDOrder)
    orEntity.orderCommentField_=(newEntity.orderCommentField)
    orEntity.orderCommentFieldForForeign_=(newEntity.orderCommentFieldForForeign)
    orEntity.emailLOV_=(newEntity.emailLOV)
  } //end of updateModelValues

  /**
   * Method to respond for button panel save.
   */
  override def onSaveClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in OR Pram class")
    try {
      /* If valid input/entity send it for save */
      if (isValid(orEntity, target)) {
        if (orGlue.saveORs(orEntity)) {
          parent.showInfo("saveORParamsSuccess", target)
          parent.btnPanel.setBtnEnabled(false, target)
        } else parent.showError("saveORParamsFailed", target)
      }
      target.appendJavaScript("$(document).ready(function(){textboxLengthCheck();});");
    } catch {
      case e: Throwable => {
        log.error("Save OrderReport parameters failed, reason:" ,e)
        parent.showErrorMsg(parent.getKeyVal("saveORParamsFailed") + ":" + e.getMessage(), target)
      } //end of case
    }
  } //end of save click	

  /**
   * Method to respond for button panel cancel.
   */
  override def onCancelClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in OR Pram class")
    try {
      val orEntityNew = getEntityData()

      /* If user gives the invalid input and cursor is not coming out
			 * While refresh the data, we need to tell the component that your model is changed.
			 * then only it allows component to render with underlying model value */
      tbCorrLeadtimeBBXDOrder.modelChanged()

      updateModelValues(orEntityNew)
      target add mainwmc
      target.appendJavaScript("$(document).ready(function(){textboxLengthCheck();});");
      parent.showInfo("reloadORParamsSuccess", target)
      parent.btnPanel.setBtnEnabled(false, target)
    } catch {
      case e: Throwable => {
        log.error("Restting orderreport parameters failed, reason:" ,e)
         parent.showErrorMsg(parent.getKeyVal("reloadORParamsFailed") + ":" + e.getMessage(), target)
      }
    }
  } //end of cancel click.

  /** Set initial component status */
  if (isAdmin) setEnableComponents(true)
  else setEnableComponents(false)

  /**
   * To validate the given input,
   * otherwise the message will be send it to the feedback panel
   */
  def isValid(entity: OrderReportsEntity, target: AjaxRequestTarget): Boolean = {
    var sb = new StringBuffer
    var isValid = true
    try {
      /* CorrectionLeadtime BBXDOrder validation, it must be integer ant not grater 
			 * than 0 and value is mandatory */
      sb.append(validate.isValidCLTimeBBXDOrder(tbCorrLeadtimeBBXDOrder.getValue()))
      if (sb.length == 0) sb.append(validate.isValidCorrLeadtimeBBXDOrder(entity.correctionLeadtimeBBXDOrder.get))
      if (sb.length == 0) sb.append(validate.isValidOrderCommentField(entity.orderCommentField))
      if (sb.length == 0) sb.append(validate.isValidOrderCommentFieldForForeign(entity.orderCommentFieldForForeign))
      sb.append(validate.isValidEmailID(entity.emailLOV))
    } catch {
      case e: Throwable => {
        log.error("OrderReportParam validation is failed dueto the following reason:" ,e)
        throw e
      }
    }

    if (sb.length > 0) {
      /* Show it in feedback panel */
      parent.showErrorMsg(sb.toString(), target)
      isValid = false
    }
    
    isValid 
  } //end of doValidate 

  /**
   * Enable/Disable the components of steeringParamTabPanel components based on
   * edit check box selection
   */
  def setEnableComponents(isEnable: Boolean): Unit = {
    cbConSunForLTCorr setEnabled isEnable
    cbTPrintOnLocalAndEng setEnabled isEnable
    cbPrintForeignCurr setEnabled isEnable
    cbPriceOnOrders setEnabled isEnable
    cbPrintTotalOrderValue setEnabled isEnable
    tbCorrLeadtimeBBXDOrder setEnabled isEnable
    taOrderCommentField setEnabled isEnable
	taOrderCommentFieldForForeign setEnabled isEnable
    taEmailLOV setEnabled isEnable
  } //end of setEnableComponents

  /**
   * To get the entity data from DB
   */
  def getEntityData(): OrderReportsEntity = {
    orGlue.loadOrderReportsParam
  }

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(orderReportsForm, "onchange");
}