package net.metrosystems.base.web.component.wmc

import org.apache.wicket.model.Model
import org.apache.wicket.AttributeModifier
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.html.WebMarkupContainer

class MessageWmc[T](id: String, item: Item[T], getSelIndex: ()=>Int = ()=> 0) extends WebMarkupContainer(id) {
 val classModifier = item.getIndex() match {
   case 0 => if (item.getIndex() == 0) "odd" else "odd"
    case _ => if (item.getIndex() == getSelIndex()) "odd" else "odd"
  }
  
  val evenOddModel = new Model(classModifier)
  this.add( new AttributeModifier("class", true, evenOddModel))

  item.setOutputMarkupId(true)

} 