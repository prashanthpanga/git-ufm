package net.metrosystems.base.web.component.label

import org.apache.wicket.model.IModel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.extensions.ajax.markup.html.AjaxEditableLabel

object MSAjxEditableLabel {
  
  def apply[T](id : String, label : T) {
    new MSAjxEditableLabel(id, VarModel[T](label))
  }

  def apply[T](id : String, model : IModel[T]) {
    new MSAjxEditableLabel(id, model)
  }
}

class MSAjxEditableLabel[T](id : String,  model : IModel[T]) extends AjaxEditableLabel(id, model) {	
  this.setType(model.getObject().getClass())
}