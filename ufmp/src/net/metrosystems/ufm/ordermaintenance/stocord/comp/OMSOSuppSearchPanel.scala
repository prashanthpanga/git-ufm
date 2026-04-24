package net.metrosystems.ufm.ordermaintenance.stocord.comp


import org.apache.wicket.model.ResourceModel
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.supplierassignment.entity.SASuppSrchGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.supplierassignment.entity.SASuppSrchFilterEntity
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.ufm.supplierassignment.entity.SASuppSrchRsltEntity
import net.metrosystems.base.web.component.button.MSAjaxButton
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.ufm.ordermaintenance.entity.{OMFilterEntity, SuppResultEntity}
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOArticleEntity
import net.metrosystems.ufm.preordering.comp.PreOrderSuppResultPanel
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior

class OMSOSuppSearchPanel(id: String, var modal: MSModalWindow, var ms: OMScreen,var modalEnty: OMSOOrderEntity, parent: OMSOBasePanel,var  fltrEnty:OMSOArticleEntity ) extends Panel(id) {
  
  /**switching visibility of supplier result block, creating form, form components and adding them to it*/
  var isSupSrchBlockVisible = false
  var selSupEnty: SuppResultEntity = null
  val glue=parent.readGlue
  
val supSrchForm = new Form("supSrchForm")
  supSrchForm.setOutputMarkupId(true)
  this add supSrchForm

  val previousSelectedSupN=fltrEnty.filterEntySupNo
  val previousSelectedSupName=fltrEnty.filterEntySupName
  fltrEnty.filterEntySupNo_=("")
  
  fltrEnty.filterEntySupName_=("")
  if(fltrEnty.filterEntySupNo==null)fltrEnty.filterEntySupNo_=("")
  var filterEntySupNo = MSRichGenTextField[String]("supNo", VarModel(fltrEnty.filterEntySupNo, fltrEnty.filterEntySupNo_=), supSrchForm)
  filterEntySupNo.setOutputMarkupId(true)
  filterEntySupNo.add(new PatternValidator("[0-9 ]+"))

  var filterEntySupName = MSRichGenTextField[String]("supName", VarModel(fltrEnty.filterEntySupName, fltrEnty.filterEntySupName_=), supSrchForm)
  filterEntySupName.setOutputMarkupId(true)

  var supSrchBtn = MSAjaxLink("supSrchBtn",
    (target: AjaxRequestTarget) => {
      doSupSrchExecute(target)
      //position modal window to center
      target.appendJavaScript("Wicket.Window.get().center();")
      ms.rootPageParameters.set("srchClick", "true")
    },
    (target: AjaxRequestTarget) => {})
  supSrchForm.add(supSrchBtn)

  /**
   *  On change event on Supplier No
   */
  filterEntySupNo.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      fltrEnty.filterEntySupName_=("")
      if (fltrEnty.filterEntySupNo != null && !fltrEnty.filterEntySupNo.isEmpty()) {
        /*val supList = glue.getSupplierList(fltrEnty)
        val isSupplierAvailable = supList.groupBy(_.supNo).contains(fltrEnty.filterEntySupNo.toInt)*/
       
      } 
     
      clearSupBlock(target)
    }
  })

  /**
   *  On change event on Supplier Name
   */
  filterEntySupName.add(new AjaxFormComponentUpdatingBehavior("onchange") {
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
    log.info("supplier search called with criteria No: " + fltrEnty.filterEntySupNo + " ************* name: " + fltrEnty.filterEntySupName)
    try {
      if (true) {
        val supList = glue.getSupplierList(fltrEnty)
        supList.foreach(suplele => {
          if (suplele.supNo.equals(modalEnty.suppNo)) supList.-=(suplele)
        })
        if (supList.size >= 1) {
          val supRsltPanel = new OMSOSuppSrchRsltPanel("supRsltPanel", supList.toList, this, ms, parent)
          //OMSOSuppSrchRsltPanel(id: String, var masterList: List[SuppResultEntity], parent: OMSOSuppSearchPanel, ms: OMScreen)
          supBlockWmc addOrReplace (supRsltPanel)
          isSupSrchBlockVisible = true
          //  target.appendJavaScript("Wicket.Window.get().content.style.height = '660px';")
        } else {
          isSupSrchBlockVisible = false
          val frtdt = if (fltrEnty.filterEntySupNo != "") fltrEnty.filterEntySupNo.toInt else 0
          val isSupplierAvailable = supList.groupBy(_.supNo).contains(frtdt)

          if (supList.isEmpty) ms.showInfo("noSupData", target) else {
            fltrEnty.filterEntySupNo_=(supList.head.supNo.toString())
            fltrEnty.filterEntySupName_=(supList.head.supName)
            target.add(filterEntySupNo)
            target.add(filterEntySupName)
          }
          //target.appendJavaScript("Wicket.Window.get().content.style.height = '500px';")
        }
        target.add(supBlockWmc)
      } else {
        ms.showErrorMsg("Eroor  while loading Supplier", target)
      }
    } catch {
      case e: Exception =>
        log.error(" Loading article is failed :", e)
        ms.showErrorMsg("In memory data not loaded.Please contact Administrator...", target)
    }
  } //end of onExecute 

  /**To change sup no, sup name dynamically when different supplier is selected from supplier search panel*/
  def changeSup(selSup: SuppResultEntity, target: AjaxRequestTarget): Unit = {
    fltrEnty.filterEntySupNo_=(selSup.supNo.toString())
    fltrEnty.filterEntySupName_=(selSup.supName)
    target add filterEntySupNo
    target add filterEntySupName
  } //end of changeSup

  /**wmc for sup srch -- create and add to panel*/
  val supBlockWmc = MSWebMarkupContainer("supBlockWmc") (MSCompSettings(() => isSupSrchBlockVisible, () => true)) 
  supBlockWmc.setOutputMarkupId(true)
  supBlockWmc.setOutputMarkupPlaceholderTag(true)
  supSrchForm.add(supBlockWmc)

  /**Set supplier selection object */
  def setSupplierResultEntity(entity: SuppResultEntity) = selSupEnty_=(entity)   
}