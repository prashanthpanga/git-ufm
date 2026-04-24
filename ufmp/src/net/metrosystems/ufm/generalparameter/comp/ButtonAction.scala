package net.metrosystems.ufm.generalparameter.comp

import org.apache.wicket.ajax.AjaxRequestTarget

import net.metrosystems.base.util.UFMLogger.log

/**
 * see MboCompHier - it will explain how SEPARATION of CONCERNS is done in UFM+
 */
trait ButtonAction { 
  def onSaveClick(target: AjaxRequestTarget) {
  	log.debug("Button click is triggered in trait")
  }//end of save click
  
  def onCancelClick(target: AjaxRequestTarget) {	
		log.debug("Button click is triggered in trait")					
	}//end of cancel click.
}