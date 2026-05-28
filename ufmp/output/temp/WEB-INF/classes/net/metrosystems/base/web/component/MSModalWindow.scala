package net.metrosystems.base.web.component

import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.model.IModel
import org.apache.wicket.model.Model


class MSModalWindow( id : String,model: IModel[_]) extends ModalWindow(id, model)  {
	def this(id:String) = this(id, new Model())
	setOutputMarkupId(true)
	
}