package net.metrosystems.base.web.component.wmc

import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.Item

class ReportWMC[T](id: String, item: Item[T]) extends WebMarkupContainer(id){
  
	item.setOutputMarkupId(true)
	
}



