package net.metrosystems.base.web.component.wmc

import org.apache.wicket.AttributeModifier
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.model.Model

class AssortWMC[T](id: String, item: Item[T]) extends WebMarkupContainer(id) {

  val classModifier = item.getIndex() % 2 match {
    case 0 => "even"
//    case 0 => if (item.getIndex() == 0) "even" else "even"
    case _ => "odd"
  }

  val evenOddModel = new Model(classModifier)
  this.add( new AttributeModifier("class", true, evenOddModel))

  item.setOutputMarkupId(true)
  
}

