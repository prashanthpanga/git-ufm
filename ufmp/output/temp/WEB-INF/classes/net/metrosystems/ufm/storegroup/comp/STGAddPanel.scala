package net.metrosystems.ufm.storegroup.comp

import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.ufm.storegroup.STGScreen
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.{ MSAjaxSubmitLink, MSAjaxLink }
import net.metrosystems.ufm.storegroup.entity.StoreGroupEntity
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log

class STGAddPanel(id: String, modal: MSModalWindow, ms: STGScreen) extends Panel(id) {

  var storeGroupName: String = ""

  val modalform = new Form("storegroupform")
  modalform.setOutputMarkupId(true)
  this add modalform

  val storeGrpName = new MSRichGenTextField("addstoregroup", VarModel(storeGroupName, storeGroupName_=))
  storeGrpName.setOutputMarkupId(true)
  modalform add storeGrpName

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", modalform,
    /**
     *  if no Values are transfered, check if form processing was done
     * and have in Mind that F7/F8 use AJAX  (no form processing by default!)
     */
    (target: AjaxRequestTarget, form: Form[_]) => {

      doOnExcute(target)

    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  modalform add okSubmitLink

  def doOnExcute(target: AjaxRequestTarget) = {
    log.debug("new storegroupname is:" + storeGroupName)
    ms.getSTGGlue().addNewStoreGroup(storeGroupName)
    ms.buttonPanel.operation.doRefresh(target)
    modal.close(target)
  }

  /** Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  modalform add lnk

  /**
   * Will respond for dialog abort.
   */
  def onAbort(target: AjaxRequestTarget) = {
    target.add(getPage())
    modal.close(target)

  } // end of onAbort()

}