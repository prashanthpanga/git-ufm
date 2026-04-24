package net.metrosystems.ufm.ordermaintenance

/**
 * Class to maintain the button panel actions related to Order maintenance
 * each button panel class in order maintenance has to be extended this class.
 */
class OMEmptyButtonPanel(id:String, ms:OMScreen) extends OMBaseButtonPanel(id) {
  this.setOutputMarkupId(true)
}//end of class.