package net.metrosystems.test.mixinprocess

import org.apache.wicket.markup.html.panel.Panel

/**
 * Have in mind that the order of mixing in is essential - Traits are mixed in from RIGHT to LEFT!!!
 * see MboCompHier to get an explanation on how SEPARATION of CONCERNS is done here.
 * 
 */
class MboBasePanel(id: String) extends Panel(id)  with MboProcess1 with MboCompHier {

  
}

