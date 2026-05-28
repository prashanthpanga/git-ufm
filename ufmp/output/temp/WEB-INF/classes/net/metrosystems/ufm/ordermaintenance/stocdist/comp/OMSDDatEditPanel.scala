package net.metrosystems.ufm.ordermaintenance.stocdist.comp

import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.validation.validator.StringValidator
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.{ MSRichDateTextField, MSRichGenTextField }
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDArticleEntity
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

/**
 * This panel is to create a new cutoff time
 * User will give his input and on clicking a new cuttoff time will be added
 */
class OMSDDatEditPanel(id: String, window: MSModalWindow, modalEnty: OMSDArticleEntity, ms: OMScreen) extends MSFilterPanel(id, window) {
  var isEnableOk = true
  var isEnableDelete = true
  var isEnableSD = true
  val form = new Form("EditModalForm")
  add(form)

  var delDay = new MSRichDateTextField("delDay", VarModel(modalEnty.distDelDay, modalEnty.distDelDay_=))
  delDay.setEnabled(true)
  delDay.setOutputMarkupId(true)
  form.add(delDay)

  /**check the delDay valid or not */
  delDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
       ms.removeMsg(target)
      if (!DateUtil.isPastDate(modalEnty.orgDistDelDay)) { //need to work on validation
        checkDelDay(modalEnty, target)
      }
    }
  })

  def checkDelDay(modalEnty: OMSDArticleEntity, target: AjaxRequestTarget) = {

    if (DateUtil.isSunday(modalEnty.distDelDay) && RootApp.isSundayDeliveryDay != "1") { 
      modalEnty.distDelDay = modalEnty.orgDistDelDay
      ms.showErrorMsg(ms.getKeyVal(""),target)
    } else if (DateUtil.isSaturday(modalEnty.distDelDay) && RootApp.isSaturdayDeliveryDay != "1") {
      modalEnty.distDelDay = modalEnty.orgDistDelDay
      ms.showErrorMsg(ms.getKeyVal(""),target)
    } else if (modalEnty.distDelDay.before(DateUtil.today)) {
      modalEnty.distDelDay = DateUtil.today
    }

    if (!DateUtil.isSameDay(modalEnty.orgDistDelDay, modalEnty.distDelDay)) {
      modalEnty.oldDistDelDay_=(modalEnty.orgDistDelDay)
      ms.sdBtnPnl.artEnSaveStatus_=(true)
    }
    target.add(delDay)
  }

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      isEnableOk = false
      onExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okButton)

  f7FocusComp = delDay

  def onExecute = (target: AjaxRequestTarget) => {
    try {
      log.trace("...called onExecute")
      if (modalEnty.isDelDayChanged) {
        target.add(omEditBtnWmc)
      }
    } catch {
      case e: Throwable => log.error("",e)
    }
  } //end of onExecute

  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred in OM Screen***********") }
  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }

  /**
   * To respond delete button
   */

  val omEditBtnWmc = new WebMarkupContainer("btnWmc")
  omEditBtnWmc.setOutputMarkupId(true)
  omEditBtnWmc.setOutputMarkupPlaceholderTag(true)
  form.add(omEditBtnWmc)

  def isDelEnable = modalEnty.isDelDayChanged
  val deleteDisable = MSAjaxLink("delete_Disable", doDisableFunc, doErrorFunc, omEditBtnWmc)(MSCompSettings(() => !isDelEnable, () => false))
  val delete = MSAjaxLink("delete", doDelProcess, doErrorFunc, omEditBtnWmc)(MSCompSettings(() => isDelEnable, () => isDelEnable))

  val changeDelDayDisable = MSAjaxLink("changeDelDay_Disable", doDisableFunc, doErrorFunc, omEditBtnWmc)(MSCompSettings(() => !isDelEnable, () => false))
  val changeDelDay = MSAjaxLink("changeDelDay", doChangeDelDayProcess, doErrorFunc, omEditBtnWmc)(MSCompSettings(() => isDelEnable, () => isDelEnable))
  /**
   * To respond cancel button
   */
  val cancel = MSAjaxLink("cancel", (target: AjaxRequestTarget) => { onAbort(target) }, (target: AjaxRequestTarget) => { onAbort(target) }, omEditBtnWmc)

  def doDelProcess = (target: AjaxRequestTarget) => {
    try {
      log.trace("...called doDelProcess")
      ms.removeMsg(target)
      val ordArtList = ms.sdArtPnl._masterList.filter(artEntity => artEntity.ordNo == modalEnty.ordNo && artEntity.avg != modalEnty.avg)
      ordArtList.foreach(artEntity => {
        artEntity.oldDistDelDay_=(modalEnty.oldDistDelDay)
        artEntity.distDelDay_=(modalEnty.distDelDay)
        artEntity.changeType_=(StateChangeType.UPDATE)
      })
      target.add(ms.sdPnl.articlePnl.artWmc)
      target.add(ms.sdBtnPnl.artwmc)
      window.close(target)

    } catch { case e: Throwable => log.error("",e) }
  }

  def doChangeDelDayProcess = (target: AjaxRequestTarget) => {
    try {
      log.trace("...called doChangeDelDayProcess")
      ms.removeMsg(target)
      val ordArtList = ms.sdArtPnl._masterList.filter(artEntity => artEntity.ordNo == modalEnty.ordNo && artEntity.avg != modalEnty.avg)
      ordArtList.foreach(artEntity => {
        artEntity.oldDistDelDay_=(modalEnty.oldDistDelDay)
        artEntity.distDelDay_=(modalEnty.distDelDay)
        artEntity.changeType_=(StateChangeType.UPDATE)
      })
      target.add(ms.sdPnl.articlePnl.artWmc)
      target.add(ms.sdBtnPnl.artwmc)
      window.close(target)
    } catch { case e: Throwable => log.error("",e) }
  }

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    ms.removeMsg(target)
    modalEnty.distDelDay = ms.sdPnl.tempArticleEntity.distDelDay
    modalEnty.oldDistDelDay = ms.sdPnl.tempArticleEntity.oldDistDelDay
    window.close(target)
  }

  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
      ms.removeMsg(target)
      modalEnty.distDelDay = ms.sdPnl.tempArticleEntity.distDelDay
      modalEnty.oldDistDelDay = ms.sdPnl.tempArticleEntity.oldDistDelDay
      true
    }
  })

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");

  override def onInitialize() {
    super.onInitialize()
    ms.sdPnl.tempArticleEntity = OMSDArticleEntity(0, modalEnty.art, modalEnty.variant, modalEnty.gebi, modalEnty.ufmOrdPrice, modalEnty.ordNo, modalEnty.moq, modalEnty.ordFactor, modalEnty.distOrdStatus, modalEnty.stocOrdDay, modalEnty.stocDelDay, modalEnty.distDelDay, modalEnty.distOrdDay, modalEnty.suppNo, modalEnty.suppName, modalEnty.phyQty, modalEnty.ordQty, modalEnty.distQty, modalEnty.projArtId, 0, modalEnty.expNr)
    ms.sdPnl.tempArticleEntity.orgDistDelDay_=(modalEnty.distDelDay)
  } //end of onInitialize

}// end of OMSDDatEditPanel  class 