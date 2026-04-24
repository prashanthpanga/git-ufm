package net.metrosystems.ufm.stockassignment.comp

import org.apache.wicket.markup.html.panel.Panel

/**
 * This base Class contains Methods which are the same for the Article and DC Panel.
 * Both often show the same data from another viewpoint (DC or Article) therefore there may be some methods which are 
 * the same for both panels. 
 */

class StockAssignArtDCBasePanel(id : String) extends Panel (id){}