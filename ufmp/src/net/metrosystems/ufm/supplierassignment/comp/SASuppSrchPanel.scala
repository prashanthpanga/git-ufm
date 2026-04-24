package net.metrosystems.ufm.supplierassignment.comp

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

class SASuppSrchPanel(id: String, var modal: MSModalWindow, var parent: SAScreen) extends Panel(id) {
  /**switching visibility of supplier result block, creating form, form components and adding them to it*/
  var isSuplrBlockVisible = false
  var suplrSrchGlue: SASuppSrchGlue = null
  val title = new ResourceModel("saSuplrSrchTitle").getObject().trim()
  modal.setTitle(title)
  setOutputMarkupId(true)

  var srchForm = new Form("srchForm")
  srchForm.setOutputMarkupId(true)
  add(srchForm)

  //temporary
  var enty = SASuppSrchFilterEntity("", "")

  var srchSuplrNo = MSRichGenTextField[String]("srchSuplrNo", VarModel(enty.supNo, enty.supNo_=), srchForm)
  srchSuplrNo.setOutputMarkupId(true)
  srchSuplrNo.add(new PatternValidator("[0-9 ]+"))

  /*var srchSuplrName = MSRichGenTextField[String]("srchSuplrName", VarModel(enty.supName, enty.supName_=), srchForm)
  srchSuplrName.setOutputMarkupId(true)*/

  var srchBtn = MSAjaxButton("srchBtn",
    (target: AjaxRequestTarget, form: Form[_]) => {
      doSupSrchExecute(target)
      target.appendJavaScript("Wicket.Window.get().center();")
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.error("Error occured while supplier search")
    });
  srchForm add (srchBtn)
  srchForm.setDefaultButton(srchBtn)

  /* To add the enter key behavior */
  //srchForm.add(new RuturnBehavior(doSupSrchExecute))

  /**
   * To clear the supplier block. called while closing the modal window
   *
   */
  def clearSupBlock(target: AjaxRequestTarget) = {
    isSuplrBlockVisible = false
    target.appendJavaScript("Wicket.Window.get().content.style.height = '500px';")
    target.appendJavaScript("Wicket.Window.get().center();")
    target.add(suplrBlock)
  } //end of clearSupBlock

  /**
   * onExecute for supplier form 
   */
  def doSupSrchExecute = (target: AjaxRequestTarget) => {
    parent.mainPage.removeMsg(target)
     if((enty.supNo != null &&  !enty.supNo.trim.isEmpty())|| (enty.supName != null &&  !enty.supName.trim.isEmpty())) log.info("supplier search called with criteria No: " + enty.supNo + "  name: " + enty.supName)
    try {
      val projId = parent.mainPage.pageParameters.get("pid").toLong()
      val ordCycle = parent.mainPage.pageParameters.get("cut").toInt()
      val ordDate = DateUtil.getDate(parent.mainPage.pageParameters.get("od").toString())
      val delDate = DateUtil.getDate(parent.mainPage.pageParameters.get("ddsid").toString())
      val puar = parent.mainPage.pageParameters.get("puar").toString()
      val ordType = RootAppConstants.ORDER_TYPE_BBXD_ORDER_STRING

      val supList: ListBuffer[SASuppSrchRsltEntity] = if (parent.level.equalsIgnoreCase("ArtLevel")) getSuplrSrchGlue.getSuplrList(ordDate, delDate, projId, ordCycle, ordType, enty, null)
      else getSuplrSrchGlue.getSuplrList(ordDate, delDate, projId, ordCycle, ordType, enty, parent.saDCPanel.selectedDCEntity)

      supList.foreach(suplele => {
        if (parent.level.equalsIgnoreCase("ArtLevel")) {
          parent.mainPage.saArtList.selectedArticle.supplierList.foreach(sup => {
            if (suplele.supNo.equals(sup.supplierNo)) supList.-=(suplele)
          })
        } else {
          parent.saDCPanel.selectedDCEntity.supplierList.foreach(sup => {
            if (suplele.supNo.equals(sup.supplierNo)) supList.-=(suplele)
          })
        }
      })
      if (supList.size > 0) {
        val supRsltPanel = new SASuppSrchRsltPanel("supRsltPanel", supList.toList.distinct, SASuppSrchPanel.this)
        suplrBlock addOrReplace (supRsltPanel)
        isSuplrBlockVisible = true
        //target.appendJavaScript("Wicket.Window.get().content.style.height = '660px';")
      } else {
        isSuplrBlockVisible = false
        parent.mainPage.showInfo("noSupData", target)
        //target.appendJavaScript("Wicket.Window.get().content.style.height = '500px';")
      }
      target.add(suplrBlock)
    } catch {
      case e: Exception =>
        log.error(" Loading article is failed :" ,e)
        parent.mainPage.showErrorMsg("In memory data not loaded.Please contact Administrator...", target)
    }
  } //end of onExecute 

  val suplrBlock = MSWebMarkupContainer("suplrBlock")(MSCompSettings(() => isSuplrBlockVisible, () => true))
  suplrBlock.setOutputMarkupId(true)
  suplrBlock.setOutputMarkupPlaceholderTag(true)
  SASuppSrchPanel.this add suplrBlock

  def closeModal = (target: AjaxRequestTarget) => {
    modal.close(target)
  }

  /**create Glue object with selected filter entity*/
  def getSuplrSrchGlue = {
    if (suplrSrchGlue == null) suplrSrchGlue = new SASuppSrchGlue(parent.saArtList.selectedArticle)
    suplrSrchGlue
  } //end of getDsdGlue

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(srchForm, "onblur")
}