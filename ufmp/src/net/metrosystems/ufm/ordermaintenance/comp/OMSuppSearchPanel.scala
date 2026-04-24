package net.metrosystems.ufm.ordermaintenance.comp

import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.util.UFMLogger.log
import java.util.Date
import net.metrosystems.ufm.dsd.entity.{DSDOrdSupSrchGlue, DSDOrdGlue }
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDReadGlue
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.entity.{OMFilterEntity, SuppResultEntity}
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink

object OMSuppSearchPanel {
  def apply(id: String, fltrEnty: OMFilterEntity, ms: OMScreen) = {
    new OMSuppSearchPanel(id, fltrEnty, ms)
  }
}

@serializable
class OMSuppSearchPanel(id: String, fltrEnty: OMFilterEntity, ms: OMScreen) extends Panel(id) {

  /**switching visibility of supplier result block, creating form, form components and adding them to it*/
  var isSupSrchBlockVisible = false
  var selSupEnty: SuppResultEntity = null
  val omxdReadGlue = new OMXDReadGlue(Some(fltrEnty))

  val supSrchForm = new Form("supSrchForm")
  supSrchForm.setOutputMarkupId(true)
  this add supSrchForm

  var supNo = MSRichGenTextField[String]("supNo", VarModel(fltrEnty.supNo, fltrEnty.supNo_=), supSrchForm)
  supNo.setOutputMarkupId(true)
  supNo.add(new PatternValidator("[0-9 ]+"))

  var supName = MSRichGenTextField[String]("supName", VarModel(fltrEnty.supName, fltrEnty.supName_=), supSrchForm)
  supName.setOutputMarkupId(true)

  var supSrchBtn = MSAjaxLink("supSrchBtn",
    (target: AjaxRequestTarget) => {
      doSupSrchExecute(target)
      //position modal window to center
      //target.appendJavaScript("Wicket.Window.get().center();")
      ms.rootPageParameters.set("srchClick", "true")
    },
    (target: AjaxRequestTarget) => {})
  supSrchForm.add(supSrchBtn)

  /**
   *  On change event on Supplier No
   */
  supNo.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      fltrEnty.supName_=("")
      if (fltrEnty.supNo != null && !fltrEnty.supNo.isEmpty()) {
        val supList = omxdReadGlue.getSupplierList()
        val isSupplierAvailable = supList.groupBy(_.supNo).contains(fltrEnty.supNo.toInt)
        isSupplierAvailable match {
          case true =>
            ms.isOrderSchemaBtnEnable = true
            ms.isOrderSchemaBtnDis = false
            ms.isOrderSchemaBtnValDis = false
            ms.isOrderSchemaBtnValEnable = false
          case false =>
            ms.isOrderSchemaBtnDis = true
            ms.isOrderSchemaBtnEnable = false
            ms.isOrderSchemaBtnValDis = false
            ms.isOrderSchemaBtnValEnable = false
        }
      } else {
        ms.isOrderSchemaBtnDis = true
        ms.isOrderSchemaBtnEnable = false
        ms.isOrderSchemaBtnValDis = false
        ms.isOrderSchemaBtnValEnable = false
      }
      target.add(supName)
      fltrEnty.isOSChk = false
     target.add(ms.yellowPanel.modalpanel.osBtnwmc)
      clearSupBlock(target)
    }
  })

  /**
   *  On change event on Supplier Name
   */
  supName.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      ms.rootPageParameters.set("srchClick", "false")
      clearSupBlock(target)
    }
  })

  /**
   * To clear the supplier block. called while closing the modal window
   *
   */
  def clearSupBlock(target: AjaxRequestTarget) = {
    isSupSrchBlockVisible = false
    //target.appendJavaScript("Wicket.Window.get().content.style.height = '500px';")
    //target.appendJavaScript("Wicket.Window.get().center();")
    target.add(supBlockWmc)
  } //end of clearSupBlock

  /**
   * onExecute for supplier form
   */
  def doSupSrchExecute = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    log.info("supplier search called with criteria No: " + fltrEnty.supNo + " ************* name: " + fltrEnty.supName)
    try {
      var sbRes = ms.validate.isValidSupCriteria(fltrEnty)
      if (sbRes.length <= 0) {
        val supList = omxdReadGlue.getSupplierList()
        if (supList.size > 1) {
          val supRsltPanel = new OMSuppResultPanel("supRsltPanel", supList, this, ms)
          supBlockWmc addOrReplace (supRsltPanel)
          isSupSrchBlockVisible = true
          //target.appendJavaScript("Wicket.Window.get().content.style.height = '660px';")
        } else {
          isSupSrchBlockVisible = false
          val isSupplierAvailable = supList.groupBy(_.supNo).contains(fltrEnty.supNo.toInt)
          isSupplierAvailable match {
            case true =>
              ms.isOrderSchemaBtnEnable = true
              ms.isOrderSchemaBtnDis = false
              ms.isOrderSchemaBtnValDis = false
              ms.isOrderSchemaBtnValEnable = false
            case false =>
              ms.isOrderSchemaBtnDis = true
              ms.isOrderSchemaBtnEnable = false
              ms.isOrderSchemaBtnValDis = false
              ms.isOrderSchemaBtnValEnable = false
          }
          if (supList.isEmpty) ms.showInfo("noSupData", target) else {
            fltrEnty.supNo_=(supList.head.supNo.toString())
            fltrEnty.supName_=(supList.head.supName)
            target.add(supNo)
            target.add(supName)
          }
          //target.appendJavaScript("Wicket.Window.get().content.style.height = '500px';")
          fltrEnty.isOSChk = false
          target.add( ms.yellowPanel.modalpanel.osBtnwmc)
        }
        target.add(supBlockWmc)
      } else {
        ms.showErrorMsg(sbRes.toString(), target)
      }
    } catch {
      case e: Exception =>
        log.error(" Loading article is failed :", e)
        ms.showErrorMsg("In memory data not loaded.Please contact Administrator...", target)
    }
  } //end of onExecute 

  /**To change sup no, sup name dynamically when different supplier is selected from supplier search panel*/
  def changeSup(selSup: SuppResultEntity, target: AjaxRequestTarget): Unit = {
    fltrEnty.supNo_=(selSup.supNo.toString())
    fltrEnty.supName_=(selSup.supName)
    target add supNo
    target add supName
  } //end of changeSup

  /**wmc for sup srch -- create and add to panel*/
  val supBlockWmc = MSWebMarkupContainer("supBlockWmc") (MSCompSettings(() => isSupSrchBlockVisible, () => true)) 
  supBlockWmc.setOutputMarkupId(true)
  supBlockWmc.setOutputMarkupPlaceholderTag(true)
  supSrchForm.add(supBlockWmc)

  /**Set supplier selection object */
  def setSupplierResultEntity(entity: SuppResultEntity) = selSupEnty_=(entity)   
}