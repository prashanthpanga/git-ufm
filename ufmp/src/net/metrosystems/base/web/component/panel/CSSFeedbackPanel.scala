package net.metrosystems.base.web.component.panel

import org.apache.wicket.markup.html.panel.FeedbackPanel

class CSSFeedbackPanel(id: String) extends FeedbackPanel(id) {
  
  /*
   * since Wicket 1.5 the feedbackpanel sets the value id+getLevelAsString as default - no use to doulbe code here ....
   */
//  override def newMessageDisplayComponent(id: String, message: FeedbackMessage) = {
//    val msgComponent = super.newMessageDisplayComponent(id, message)
//    /*
//     * add CSS class
//     */
//    log.debug("class for Feedback: " + "feedback" + message.getLevelAsString())
//    msgComponent.add(new AttributeAppender("class", new Model[String]("feedback" + message.getLevelAsString())))
//    msgComponent
//  }
}