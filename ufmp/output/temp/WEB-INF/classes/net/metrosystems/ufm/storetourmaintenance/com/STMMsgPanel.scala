package net.metrosystems.ufm.storetourmaintenance.com

import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.storetourmaintenance.STMScreen
import net.metrosystems.base.web.component.panel.MSFilterPanel
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.storetourmaintenance.entity.STMPanelEntity
import net.metrosystems.base.util.StateChangeType

class STMMsgPanel(id: String, modal: MSModalWindow,stEnty:STMPanelEntity, ms:STMPanel,mainPage:STMScreen, f: () => Unit )extends Panel(id) {
  
  var isFromOK = false
  
  
  val form = new Form("form")
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)

  
  /** OK button of a dialog */
  val updateLink = MSAjaxLink("ok",
    (target: AjaxRequestTarget) => {
      doOnExecute(target)
      modal.close(target)
    })
 form.add(updateLink)
  
 

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute") 
  if(stEnty.id != 0 )stEnty.changeType = StateChangeType.UPDATE
  else stEnty.changeType = StateChangeType.ADD
   mainPage.buttonPanel.setSaveButtonStatus(true, target)
   if(stEnty.storeTour1 == false && stEnty.storeTour2 == false && stEnty.storeTour3 == false && stEnty.storeTour4 == false) 
   mainPage.showErrorMsg("Atleast one Tour should be enable for each Store",target)
   ms.checkDiable= true 
  } //end of onExecute
  

   
   /**
   * Will respond for dialog abort.
   */
  
  val keepLink = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      log.debug("get to previous store tour state by click cancel button  :")
       f()
       target.add(ms.mainwmc)
       ms.checkDiable= true
       modal.close(target)
    },
    (target: AjaxRequestTarget) => {})

  form.add(keepLink)
}

