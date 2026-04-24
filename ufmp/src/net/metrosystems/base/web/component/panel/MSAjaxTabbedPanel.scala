package net.metrosystems.base.web.component.panel

import scala.collection.JavaConversions.seqAsJavaList
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.behavior.Behavior
import org.apache.wicket.extensions.markup.html.tabs.ITab
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.extensions.ajax.markup.html.tabs.AjaxTabbedPanel
import org.apache.wicket.markup.head.OnDomReadyHeaderItem
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import org.apache.wicket.ajax.attributes.AjaxCallListener
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.util.MSAjaxSettings

/**
 * btnMarkup is the markup of the button that flags the state (changed or not).
 * Usually it  is the savebutton on Buttonpanel
 */
class MSAjaxTabbedPanel(id: String, tabs: List[ITab], btnMarkup: String, form: Form[_], fp: Component, confirmMsg: String)
  extends AjaxTabbedPanel(id, tabs) {

  this add (new Behavior() {
    //#W6S    
    //      response.render("window.onbeforeunload = function(e) {" +
    //        " if( document.getElementById('" + btnMarkup + "')!= null " +
    //        " && !document.getElementById('" + btnMarkup + "').disabled " +        
    //        " && !$('.wicket-modal').length " +
    //        " ) " +
    //        " { return '" + confirmMsg + "'; }; " + "}", "confirmunload")
    override def renderHead(comp: Component, response: IHeaderResponse) {
      val str = "window.onbeforeunload = function(e) {" +
        " if( document.getElementById('" + btnMarkup + "')!= null " +
        " && !document.getElementById('" + btnMarkup + "').disabled " +        
        " && !$('.wicket-modal').length " +
        " ) " +
        " { return '" + confirmMsg + "'; }; " + "}"
      response.render(OnDomReadyHeaderItem.forScript(str))
    }
  })
  //#W6E  
  override def newLink(id: String, index: Int) = {

    val ajaxLink = MSAjaxSubmitLink(id, form,
      (target: AjaxRequestTarget, form: Form[_]) => {
        setSelectedTab(index);
        if (target != null) {
          target.add(MSAjaxTabbedPanel.this);
        }
        onAjaxUpdate(target);
      },
      (target: AjaxRequestTarget, form: Form[_]) => {
        target.add(fp);
      })(MSAjaxSettings(new AjaxCallListener() {
          override def getPrecondition(component: Component): CharSequence = {
            " if( document.getElementById('" + btnMarkup + "')!= null " +
              "&& !document.getElementById('" + btnMarkup + "').disabled " +
              "&& !confirm('" + confirmMsg + "') ) " +
              " { return false; }; "
          }
        }))   
    ajaxLink
  }
}