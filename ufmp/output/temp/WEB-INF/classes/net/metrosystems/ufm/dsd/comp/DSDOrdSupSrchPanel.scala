package net.metrosystems.ufm.dsd.comp

import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.dsd.DSDOrdScreen
import net.metrosystems.base.util.UFMLogger.log
import java.util.Date
import net.metrosystems.ufm.dsd.entity.{ DSDOrdSelFilterEntity, DSDOrdSupRsltEntity, DSDOrdSupSrchGlue, DSDOrdGlue }
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.Component
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

class DSDOrdSupSrchPanel(id: String, fltrEnty: DSDOrdSelFilterEntity, ms: DSDOrdScreen,mainForm: Form[_]) extends Panel(id) {

  /**switching visibility of supplier result block, creating form, form components and adding them to it*/
  var isSupSrchBlockVisible = false
  var selSupEnty: DSDOrdSupRsltEntity = null

  val supSrchForm = new WebMarkupContainer("supSrchForm")
  supSrchForm.setOutputMarkupId(true)
  this add supSrchForm

  var supNo = MSRichGenTextField[String]("supNo", VarModel(fltrEnty.supNo, fltrEnty.supNo_=), supSrchForm)
  supNo.setOutputMarkupId(true)
  supNo.add(new PatternValidator("[0-9 ]+"))

  var supName = MSRichGenTextField[String]("supName", VarModel(fltrEnty.supName, fltrEnty.supName_=), supSrchForm)
  supName.setOutputMarkupId(true)

  var supSrchBtn = MSAjaxSubmitLink("supSrchBtn", mainForm,
    (target: AjaxRequestTarget, form: Form[_]) => {
      doSupSrchExecute(target)
      //position modal window to center
      target.appendJavaScript("Wicket.Window.get().center();")
      ms.rootPageParameters.set("srchClick", "true")
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.error("Error occured")
    });
  supSrchForm.setOutputMarkupId(true)
  supSrchForm.add(supSrchBtn)

  /**
   *  On change event on Supplier No
   */
  supNo.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      fltrEnty.supName_=("")
      target.add(supName)
      ms.yellowPanel.modalpanel.ordersLb.clear(); target.add(ms.yellowPanel.modalpanel.ordStatus)
      fltrEnty.orderNo_=(""); target.add(ms.yellowPanel.modalpanel.orderNo)
      clearSupBlock(target)
    }
  })

  /**
   *  On change event on Supplier Name
   */
  supName.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      ms.rootPageParameters.set("srchClick", "false")
      ms.yellowPanel.modalpanel.ordersLb.clear(); target.add(ms.yellowPanel.modalpanel.ordStatus)
      fltrEnty.orderNo_=(""); target.add(ms.yellowPanel.modalpanel.orderNo)
      clearSupBlock(target)
    }
  })

  /**
   * To clear the supplier block. called while closing the modal window
   *
   */
  def clearSupBlock(target: AjaxRequestTarget) = {
    isSupSrchBlockVisible = false
//#W6_S: Not working in wicket 6 migration so commented.    
//    target.appendJavaScript("Wicket.Window.get().content.style.height = '500px';")
//    target.appendJavaScript("Wicket.Window.get().center();")
    supBlockWmc.setOutputMarkupId(true)
    target.add(supBlockWmc)
  } //end of clearSupBlock
  
  /**
   * onExecute for supplier form, getting dat from data base
   */
  //this call hit the data base , present we are not using this call.
  def doSupSrchExecute1 = (target: AjaxRequestTarget) => {
    var sbRes = ms.validate.isValidSupCriteria(fltrEnty)
    if (sbRes == null) {
      val supList = new DSDOrdSupSrchGlue(fltrEnty).getResults()
      if (supList.length > 1) {
        val supRsltPanel = new DSDOrdSupRsltPanel("supRsltPanel", supList, this)
        supBlockWmc addOrReplace (supRsltPanel)
        isSupSrchBlockVisible = true

      } else {
        isSupSrchBlockVisible = false
        if (supList.isEmpty) ms.showInfo("noSupData", target) else {
          fltrEnty.supNo_=(supList.head.supNo.toString())
          fltrEnty.supName_=(supList.head.supName)
          target.add(supNo)
          target.add(supName)
        }
      }
      target.add(supBlockWmc)
    } else {
      ms.showErrorMsg(sbRes.toString(), target)
    }
  } //end of onExecute 

  /* To add the enter key behavior */
  //supSrchForm.add(new RuturnBehavior())

  /**
   * onExecute for supplier form
   */
  def doSupSrchExecute = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    log.info("supplier search called with criteria No: " + fltrEnty.supNo + " ************* name: " + fltrEnty.supName)
    try {
      var sbRes = ms.validate.isValidSupCriteria(fltrEnty)
      if (sbRes == null) {
        val dsdGlue =new DSDOrdGlue(fltrEnty)
        val isPuarWhiteList = dsdGlue.isPuarWhiteList
        var supList =List[DSDOrdSupRsltEntity]()
       supList={ 
          if(isPuarWhiteList) dsdGlue.getDSDPUARWhiteListSuppliers(fltrEnty)
        else dsdGlue.getSupplierList()
        }
        if (supList.size > 1) {
          val supRsltPanel = new DSDOrdSupRsltPanel("supRsltPanel", supList, this)
          supBlockWmc.setOutputMarkupId(true)
          supBlockWmc addOrReplace (supRsltPanel)
          
          isSupSrchBlockVisible = true
          target.appendJavaScript("Wicket.Window.get().content.style.height = '660px';")
        } else if(isPuarWhiteList) {
          isSupSrchBlockVisible = false
          if (supList.isEmpty) ms.showInfo("noWhitelistSuppData", target) else {
            fltrEnty.supNo_=(supList.head.supNo.toString())
            fltrEnty.supName_=(supList.head.supName)
            target.add(supNo)
            target.add(supName)
          }
          target.appendJavaScript("Wicket.Window.get().content.style.height = '500px';")
        }else{
          
          isSupSrchBlockVisible = false
          if (supList.isEmpty) ms.showInfo("noSupData", target) else {
            fltrEnty.supNo_=(supList.head.supNo.toString())
            fltrEnty.supName_=(supList.head.supName)
            target.add(supNo)
            target.add(supName)
          }
          target.appendJavaScript("Wicket.Window.get().content.style.height = '500px';")
        
        }
        target.add(supBlockWmc)
      } else {
        ms.showErrorMsg(sbRes.toString(), target)
      }
    } catch {
      case e: Exception =>
        log.error(" Loading article is failed :" ,e)
        ms.showErrorMsg("In memory data not loaded.Please contact Administrator...", target)
    }
  } //end of onExecute 

  /**To change sup no, sup name dynamically when different supplier is selected from supplier search panel*/
  def changeSup(selSup: DSDOrdSupRsltEntity, target: AjaxRequestTarget): Unit = {
    fltrEnty.supNo_=(selSup.supNo.toString())
    fltrEnty.supName_=(selSup.supName)
    target add supNo
    target add supName
  } //end of changeSup

  /**wmc for sup srch -- create and add to panel*/
  val supBlockWmc = new WebMarkupContainer("supBlockWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isSupSrchBlockVisible)
    }
  }
  supBlockWmc.setOutputMarkupId(true)
  supBlockWmc.setOutputMarkupPlaceholderTag(true)
  supSrchForm.add(supBlockWmc)

  /**Set supplier selection object */
  def setDSDOrdSupRsltEntity(entity: DSDOrdSupRsltEntity) = selSupEnty_=(entity)

  /**
   * on Initialize
   */
  override def onInitialize() {
    super.onInitialize()
    ms.tempFltrEnty.supNo_=(fltrEnty.supNo)
    ms.tempFltrEnty.supName_=(fltrEnty.supName)
  } //end of onInitialize
}