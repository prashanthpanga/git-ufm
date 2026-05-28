package net.metrosystems.ufm.ordermaintenance

import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.resource.ContextRelativeResource


/**
 * Order Maintenance base panel which holds the order information.
 */
class OMEmptyPanel(id: String) extends Panel(id) {
  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  this.add(img)
}//end of class.