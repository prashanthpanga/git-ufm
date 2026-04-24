package net.metrosystems.ufm.ordermaintenance

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel

/**
 * Class to maintain the button panel actions related to order maintenance
 * each button panel class in order maintenance has to be extended this class. 
 */
abstract class OMBaseButtonPanel(id: String) extends MSButtonPanel(id) {
  //def setSaveStatus(isSaveReq: Boolean, target: AjaxRequestTarget)
  //def setSendOrdStatus(isCalcReq: Boolean, target: AjaxRequestTarget)
}