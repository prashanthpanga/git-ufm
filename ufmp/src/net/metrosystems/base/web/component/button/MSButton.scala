package net.metrosystems.base.web.component.button

import org.apache.wicket.markup.html.form.Button
import org.apache.wicket.model.IModel
//import net.metrosystems.base.web.model.VarModel

object MSButton {
  // THE COMMENTED Stuff is what was done wrt. Separation of Concerns Concept, which was skipped 
//  def apply(id: String, model: IModel[java.lang.String], action: () => Unit) = new MSButton(id, model){
//    override def onSubmit(){
//      action()
//    }
//  }
  
//  def apply(id: String, model: IModel[java.lang.String]) =  new MSButton(id, model)
  
}

//class MSButton(id: String,model: IModel[java.lang.String], action: () => Unit) extends Button(id, model) {
//  override def onSubmit() {
//    action()
//  }
class MSButton(id: String,model: IModel[java.lang.String]) extends Button(id, model) {
  
}