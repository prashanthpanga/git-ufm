package net.metrosystems.ufm.orderschema.osdefinition.comp

import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger._
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.ufm.orderschema.osdefinition.entity.OSDefinitionFilterEntity
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox

class OSDetailsHeaderPanel(id: String, var modelEnty: OSDefinitionFilterEntity, mainScreen: OSDetailsScreen) extends Panel(id) {
  val succMsgForNoHolidayShift = mainScreen.getKeyVal("noholidayshiftsuccess")
  val failedMsgForNoHolidayShift = mainScreen.getKeyVal("noholidayshiftfail") 
  val wmc = new WebMarkupContainer("HeaderWmc")
  wmc.setOutputMarkupId(true)
  add(wmc)
  
  wmc.add(new MSLabel("OSDefLabel", VarModel(mainScreen.getKeyVal("osDefinition"))))
  
  wmc.add(MSRichGenTextField("OSDefNr", VarModel(modelEnty.rowId)))
  wmc.add(MSRichGenTextField("OSDefDesc", VarModel(modelEnty.defName)))  
  wmc.add(new MSLabel("ValidPeriodLabel", VarModel(mainScreen.getKeyVal("order_schema_valid_period")))) 
    
  wmc.add(MSRichGenTextField("ValidFrom", VarModel(if(modelEnty.defValidFrom == null) DateUtil.getNextDayDate() else modelEnty.defValidFrom)))
  wmc.add(MSRichGenTextField("ValidTill", VarModel(modelEnty.defValidTill)))
  
 wmc.add(new MSLabel("NoHolidayShift", VarModel(mainScreen.getKeyVal("noHolidayAllowed"))))
  MSAjaxCheckBox("addDefHolidayShift", VarModel(modelEnty.noHolidayShift, (isStatus: Boolean) => modelEnty.noHolidayShift_=(isStatus)), (target: AjaxRequestTarget) => isCheck(target), wmc)
  
   /**
   * If NoHolidayShift Check Or Uncheck
   * It Will Be Directly Save The Status In DB
   *  */
  def isCheck(target: AjaxRequestTarget) = {
    mainScreen.removeMsg(target)
    val response = mainScreen.osGlue.isNoHolidayShift(modelEnty)
    mainScreen.selGroup.lbDefs.filter(ele => ele.rowId == modelEnty.rowId).headOption match {
      case Some(x) => x.NoholidayShift = modelEnty.noHolidayShift
      case None    => // Nothing
    }
    mainScreen.doRefresh(target)
    if (response) mainScreen.showInfoMsg(succMsgForNoHolidayShift, target) else mainScreen.showErrorMsg(failedMsgForNoHolidayShift, target)
  }// end of isCheck()
  
    
  var firstRec = MSAjaxLink("FirstOSDetails", 
    (target: AjaxRequestTarget) => {
      log.debug("Show first information")      
      mainScreen.doRefresh(target)
      var selGroup = mainScreen.selGroup
      if(selGroup.lbDefs.size > 0) {
    	var selDef =  selGroup.lbDefs(0)
    	mainScreen.selGroup.selectedDefID_=(selDef._id)    	
    	modelEnty = mainScreen.reloadData(selDef, target)
    	target.add(wmc) 
    	mainScreen.doRefresh(target)
      } else {
        mainScreen.selGroup.selectedDefID_=(None)
      }            
    }, wmc)//end of onClick
  firstRec.setOutputMarkupId(true)

  var preRec = MSAjaxLink("PrevOSDetails", 
    (target: AjaxRequestTarget) => {
      log.debug("Show previous information")
      mainScreen.doRefresh(target)
      var selGroup = mainScreen.selGroup
      if (selGroup.lbDefs.size > 0) {
        var currIndex = selGroup.lbDefs.indexWhere(_._id.get == selGroup.selectedDefID.get)
        if (currIndex != -1 && (currIndex - 1) >= 0) {
          var selDef = selGroup.lbDefs(currIndex - 1)
          mainScreen.selGroup.selectedDefID_=(selDef._id)
          modelEnty = mainScreen.reloadData(selDef, target)
          target.add(wmc)
          mainScreen.doRefresh(target)
        }//end of existence check.
      } else {
        mainScreen.selGroup.selectedDefID_=(None)
      }
    }, wmc) //end of onClick
  preRec.setOutputMarkupId(true)

  var nextRec = MSAjaxLink("NextOSDetails", 
    (target: AjaxRequestTarget) => {
      try {
        log.debug("Show next information")
        mainScreen.doRefresh(target)
        var selGroup = mainScreen.selGroup
        if (selGroup.lbDefs.size > 0) {          
          var currIndex = selGroup.lbDefs.indexWhere(_._id.get == selGroup.selectedDefID.get)
          if ((currIndex + 1) < selGroup.lbDefs.size) {
            var selDef = selGroup.lbDefs(currIndex + 1)
            mainScreen.selGroup.selectedDefID_=(selDef._id)
            modelEnty = mainScreen.reloadData(selDef, target)
            target.add(wmc)
            mainScreen.doRefresh(target)
          }
        } else {
          mainScreen.selGroup.selectedDefID_=(None)
        }
      } catch {
        case e: Exception => { log.error(" Unable to get next item:" ,e) }
      }
    }, wmc)
  nextRec.setOutputMarkupId(true)
    
  var lastRec = MSAjaxLink("LastOSDetails", 
    (target: AjaxRequestTarget) => {
      log.debug("Show last information")     
      mainScreen.doRefresh(target)
      var selGroup = mainScreen.selGroup
      if(selGroup.lbDefs.size > 0) {
    	var selDef =  selGroup.lbDefs(selGroup.lbDefs.size - 1)
    	mainScreen.selGroup.selectedDefID_=(selDef._id)    	
    	modelEnty = mainScreen.reloadData(selDef, target)
    	target.add(wmc)
    	mainScreen.doRefresh(target)
      } else {
        mainScreen.selGroup.selectedDefID_=(None)
      }   
    }, wmc)
  lastRec.setOutputMarkupId(true)
}//end of OSDetailsHeaderPanel