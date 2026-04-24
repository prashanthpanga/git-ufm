package net.metrosystems.test.mixinprocess

import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel

import net.metrosystems.base.web.component.button.MSButton
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel

/**
 * Example and Explanation for separation of Concerns in UFM+
 *
 * The first trait will extend  Panel and add all components in the Hierarchy as needed 
 * trait MboCompHier extends Panel
 * 
 * The following trait(s) will extend the first and hold the business logic
 * trait MboProcess1 extends MboCompHier 
 * trait MboProcess2 extends MboCompHier
 * trait MboProcess3 extends MboCompHier
 * 
 * Then for each Process that has to be implemented will  be created like
 * class MboBasePanel1(id: String) extends Panel(id)  with MboProcess1 with MboCompHier { ... Business Logic...}
 * class MboBasePanel2(id: String) extends Panel(id)  with MboProcess1 with MboCompHier { ... Business Logic...} 
 * class MboBasePanel3(id: String) extends Panel(id)  with MboProcess1 with MboCompHier { ... Business Logic...}
 * 
 * For Links and Buttons, which have to be declared and defined inside the CompHier, 
 * define an abstract Method in CompHier and implement that in Process - see doButAction in below Example FIle
 *******************************************************************************************************************
 *  !!! USE THIS ONLY if you have different business logic behavior in one page - Best example is FlexOrderScreen!!! 
 *******************************************************************************************************************
 * 
 * WHAT WAS thought of BEFORE :
 * We initially planed to use traits with ' self: Type=>' phrases  but that did not work as needed: 
 * The order in which the Constructors are called will cause that the components will not be initalized when the Process 
 * will go through its onstructor.By that it is not easily possible to give initial values.
 *  
 */
trait MboCompHier extends Panel {
//  self: Panel => // DO NOT USE it  - it will cause problems when acessing the attributes in the Process - due to constructor call order!!!
  var textM = "pommes"

  val form = new Form("form");

  val txt =  MSRichGenTextField("text", VarModel(textM, textM_=))
  form add txt

  def doButAction()
  val but =  new MSButton("button", VarModel("hihi")){
    override def onSubmit(){
      doButAction()
    }
  }
//  {
//    override def onSubmit(){
//      
//    }
//  }
  
  form add but

  this add form

}