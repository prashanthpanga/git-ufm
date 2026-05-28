package net.metrosystems.base.web.component.link

import org.apache.wicket.markup.ComponentTag
import org.apache.wicket.markup.html.link.Link

//object MSLink {
//   // THE COMMENTED Stuff is what was done wrt. Separation of Concerns Concept, which was skipped
////  def apply(id: String, action: () => Unit) = new MSLink(id, action)
//}

//EXAMPLE
//val myLink = new MSLink("mylinkid", ()=>{ do what ever the link shall do here }, "qaCanCapture")

class MSLink[T](id: String, action: () => Unit, identifier: String="") extends Link[T](id) {
  override def onClick(){
    action()
  }
  
  /*
   * This will add  a name attribute to the Link in the case that the identifier was given.
   * By this QA can capture Links with their tools
   */
  override def onComponentTag(componentTag:ComponentTag ){
    super.onComponentTag(componentTag)
    if(identifier.length() >0){
      componentTag.put("name", identifier)
    }
  }
}