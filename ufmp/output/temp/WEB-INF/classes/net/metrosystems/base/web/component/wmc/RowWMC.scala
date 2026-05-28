package net.metrosystems.base.web.component.wmc

import org.apache.wicket.AttributeModifier
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.model.Model

/**
 * takes care that the first column is SELECTED on load,
 * and adds EVEN ODD classes for each row depending on items index
 */
class RowWMC[T](id: String, item: Item[T], getSelIndex: ()=>Int = ()=> 0) extends WebMarkupContainer(id) {
  val classModifier = item.getIndex() % 2 match {
    case 0 => if (item.getIndex() == getSelIndex()) "even selected" else "even"
//    case 0 => if (item.getIndex() == 0) "even" else "even"
    case _ => if (item.getIndex() == getSelIndex()) "odd selected" else "odd"
  }

  val evenOddModel = new Model(classModifier)
  this.add( new AttributeModifier("class", true, evenOddModel))

  item.setOutputMarkupId(true)

}