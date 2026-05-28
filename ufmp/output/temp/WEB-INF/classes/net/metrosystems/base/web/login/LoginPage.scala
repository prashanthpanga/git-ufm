package net.metrosystems.base.web.login

import org.apache.wicket.markup.html.WebPage
import org.apache.wicket.markup.html.form.{Button, Form, PasswordTextField}
import org.apache.wicket.markup.html.panel.FeedbackPanel
import org.apache.wicket.model.Model
import org.apache.wicket.request.resource.PackageResourceReference
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.welcome.Welcome
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.markup.head.CssHeaderItem
import org.apache.wicket.request.resource.CssResourceReference

class LoginPage extends WebPage {

  override def renderHead(response: IHeaderResponse) {
//    response.renderCSSReference(new PackageResourceReference(classOf[RootApp], "ufmplus.css"));
    response.render(CssHeaderItem.forReference(new CssResourceReference(classOf[RootApp], "ufmplus.css")))    
  }

  val feedbackPanel = new FeedbackPanel("feedback")
  this.add(feedbackPanel)
  val form = new Form("form")
  val username = MSRichGenTextField("Loginname", new Model("")).setRequired(true)
  var count = 0

  val passwort = new PasswordTextField("Passwort", new Model("")).setRequired(true)
  val login = new Button("button") {
    override def onSubmit() {
      count = count + 1
      if (checkUsernamePassword(username.getModelObject, passwort.getModelObject)) {
        setResponsePage(classOf[Welcome])
      } else {
        feedbackPanel error ("Anmeldung fehlgeschlagen (" + count + ", Versuch)")
      }
    }
  }
  form add username
  form add passwort
  form add login
  this add form

  def checkUsernamePassword(givenUsername: String, givenPasswort: String): Boolean = {
//    val stream = getApplication().asInstanceOf[WebApplication].getServletContext().getResourceAsStream("/WEB-INF/users.xml")
//    // read File 
//    val xmlfile = scala.xml.XML.load(stream)
//    //		check if user is in
//    var result = false; 
//    for (
//      user <- (xmlfile \\ "user").toList;
//      if ((user \ "@username").text == givenUsername);
//      if ((user \ "@password").text == givenPasswort)
//    ) {
//      result = true
//      //		get Users Roles ...
//      var roles = (user \ "@roles").text
//      var email = (user \ "@email").text
//      //				set in Context
//      val u = User(givenUsername, givenPasswort, email, roles.toInt)
//      this.getSession.asInstanceOf[WSession].user_=(u)     
//    }        
//    stream.close    
    val result = true ;
    result
  }

}

