package net.metrosystems.ufm.storequantities.comp
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.storequantities.StoreQtyScreen
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.ufm.storequantities.entity.StoreQtySelectedFilterEntity
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.storequantities.StoreQtyValidation
import net.metrosystems.base.web.session.UserPrefFilterEntity
import scala.collection.JavaConversions.asScalaSet
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions.mapAsScalaMap

class StoreQtySaveFilterPanel(id: String, modal: ModalWindow, sqsEntity: StoreQtySelectedFilterEntity, mainPage: StoreQtyScreen, sqfp: StoreQtyFilterPanel) extends Panel(id) {

  val validate = new StoreQtyValidation(mainPage)
  var isFromOK = false
  val sqpform = new Form("sqpform")
  sqpform.setOutputMarkupId(true)
  add(sqpform)
  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  sqpform.add(wmc)

  val filterName = new MSRichGenTextField("filterName", VarModel(sqsEntity.savedFilter, sqsEntity.savedFilter_=))
  filterName.setOutputMarkupId(true)
  sqpform.add(filterName)
  wmc.add(filterName)

  var okButton = MSAjaxSubmitLink("ok", sqpform,
    (target: AjaxRequestTarget, form: Form[_]) => {
      var sbRes = validate.isValidFilterSaveName(sqsEntity)
      if (sbRes == null) {
        isFromOK = true
        onExecute(target)
      } else {
        mainPage.showErrorMsg(sbRes.toString(), target)
        modal.close(target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  wmc.add(okButton)

  val lnk2 = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      modal.close(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  wmc.add(lnk2)

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    target.add(getPage())
    modal.close(target)
  }

  /** onExecute called when F7 is pressed*/
  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    if (isFromOK)
      doOnExecute(target)

  } //end of onExecute 

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    /** if F8 shall be limited to execute only when modal is shown ... */
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        var sbRes: StringBuffer = null
        var sqfEntity = StoreQtySelectedFilterEntity(sqsEntity.savedFilter,sqsEntity.sl,
          sqsEntity.puar, sqsEntity.sid, sqsEntity.sgNr, sqsEntity.artNr, sqsEntity.subSysNr,
          sqsEntity.artDesc, sqsEntity.dcNr, sqsEntity.merGroupId, sqsEntity.ordDay, "0", "0", sqsEntity.flowType, sqsEntity.articleList, sqsEntity.commSupp, sqsEntity.promo, sqsEntity.dcList,sqsEntity.cot,sqsEntity.isExactcot, sqsEntity.futureOrderDay,sqsEntity.mandArticles)
          sqfEntity.isOrd_=(sqsEntity.isOrd)
          sqfEntity.blockArtList_=(sqsEntity.blockArtList)
          if (mainPage.rootSession.userPrefFilterEntity == null) {
          mainPage.rootSession.userPrefFilterEntity = new UserPrefFilterEntity()
          mainPage.rootSession.userPrefFilterEntity.userName = mainPage.rootSession.userId()
          mainPage.rootSession.userPrefFilterEntity.sqFilterMap.put(sqfEntity.savedFilter, sqfEntity)
          mainPage.rootSession.setUserFilterPreferencesInDB()
        } else{
          mainPage.rootSession.userPrefFilterEntity.sqFilterMap.put(sqfEntity.savedFilter, sqfEntity)
          mainPage.rootSession.setUserFilterPreferencesInDB()
        }
          mainPage.showInfoMsg(mainPage.getKeyVal("SaveFilterSaved"), target)
        
        /* Get the list of saved Filters w.r.t user */
          sqfp.rootSession.setUserPref()
          sqfp.savedFilterList.clear()
          sqfp.savedFilterList ++= (sqfp.rootSession.userPrefFilterEntity.sqFilterMap.keySet().toList.sortBy { ele => ele.toLowerCase() })  
            target.add(sqfp.savedFilter)
            sqfp.onChangeForSavedFilter()    
            modal.close(target)
       
            
      } catch {
        case e: Exception => log.error("Unable to set the selected values in filter:" + e.printStackTrace())
      } //end of try.
    } else {
      log.debug("called F8, but no modal.shown ...")
    } //end of model visibility check.
  } //end of doOnExecute

}