package net.metrosystems.ufm.orderschema.osstoregroupmaintenance.comp

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.validation.validator.StringValidator
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.markup.html.form.DropDownChoice
import scala.collection.JavaConversions._
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

class CreateOSMaintenanceGroupPanel(id: String, window: MSModalWindow, parent: OSMaintStoreGroupPanel) extends MSFilterPanel(id, window) {

  val form = new Form("OSMGroupDefForm")
  form.setOutputMarkupId(true)
  add(form)
  
  /* list of osgroup types */
  var grpTypeLi = new ListBuffer[String]()
  grpTypeLi.append(RootAppConstants.ISLAND_TYP_UI)
  
  /**
   * prepare the Textfield for
   * 1. GroupName
   * 2. GroupComment
   */
  
  val oldGroupName = parent.selectedRow.groupName
  val parentList = parent._masterList.-=(parent.selectedRow)
  
  var grpName = MSRichGenTextField("groupName", VarModel(parent.selectedRow.groupName, parent.selectedRow.groupName_=))  
  grpName.add(StringValidator.maximumLength(128))
  grpName.setOutputMarkupId(true)

  form.add(grpName)

  
  // alternative to next line
//    var grpComment = MSRichGenTextField("groupComment", VarModel(parent.selectedRow.comment, (newStr: String)=> {val str = Option(newStr).getOrElse(""); parent.selectedRow.comment_=(str)}))
  var grpComment = MSRichGenTextField("groupComment", VarModel(Option(parent.selectedRow.comment),
    (opt: Option[Any]) => { val str = opt.getOrElse("").toString; parent.selectedRow.comment_=(str) }, (a: String) => { Option(a) }))

  grpComment.add(StringValidator.maximumLength(128))
  grpComment.setOutputMarkupId(true)
  form.add(grpComment)

  var groupType = new DropDownChoice("groupType", VarModel(parent.selectedRow.groupType, parent.selectedRow.groupType_=), grpTypeLi.toList)  
  groupType.setOutputMarkupId(true)
  groupType.setNullValid(true)
  form.add(groupType)

  //grpName.setRequired(true)
  f7FocusComp = grpName

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      var hasElementAlready = false
      if (parent.selectedRow.groupName.equals("")) {
        parent.getMainPage.showError("storeGroupMsg", target)

      } else {
        if (parent.addNewGroup) {
          parent.getMainPage.removeMsg(target)
          hasElementAlready = parent._masterList.filter(_.groupName.toUpperCase() == parent.selectedRow.groupName.toUpperCase()).size > 0
        } else {
          hasElementAlready = parentList.filter(_.groupName.toUpperCase() == parent.selectedRow.groupName.toUpperCase()).size > 0
        }

        if (hasElementAlready) {
          //parent.resetGroup(target)
          parent.getMainPage.showError("saveOSGroupExists", target)
        } else {
          if (!parent.addNewGroup && parent.selectedRow.isIslandGroup) {
            val sts4Disable = parent.getSts4Disable(Some(parent.selectedRow))
            val currentSts = parent.selectedRow.grpStores.filter(_.isSelected).map(_.hier_lfd.getOrElse(-1)).distinct
            val result = sts4Disable.intersect(currentSts)
            if (result.filter(_ != -1).nonEmpty) {
              val stStr = parent.selectedRow.grpStores.filter(ele => result.contains(ele.hier_lfd.getOrElse(-1))).map(_.bkz.get).sortWith(_ < _).mkString(", ")

              val params = HashMap("stores" -> stStr)
              parent.getMainPage.showInfoMsg(parent.getMainPage.getKeyValue("osMaintGroupIsland", params), target)
            } else {
              onExecute(target)
            }
          } else {
            onExecute(target)
          }
        }
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okButton)

  def onExecute = (target: AjaxRequestTarget) => {
    try {
      /* update or add new Group */
      if (parent.CreateOSMGroupDef(target)) {
        
        
        parent.enableOrDisableStsForNewIsolandGroups(target)
         /* show related Store Information to this OSMGroup */
        parent.populateChildRecords(target, parent.selectedRow.grpStores, parent.getSts4Disable(Some(parent.selectedRow)))
        target.add(getPage())
        window.close(target)
      }
    } catch {
      case e: Throwable => log.error("",e)
    }
  }

  /**
   * To respond cancel button
   */
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { parent.resetGroup(target, false); onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form ) 
      
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    window.close(target)
  }

  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
      parent.resetGroup(target, false)
      target.add(getPage())
      true
    }
  })

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  //AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");

}