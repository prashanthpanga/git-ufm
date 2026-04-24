package net.metrosystems.base.web.component.link

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxFallbackLink
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility }
import org.apache.wicket.MarkupContainer
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.component.util.MSUpdateAttribs
import net.metrosystems.base.web.component.util.MSAjaxSettings
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.RootWebpage
import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.Component
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener

object MSAjaxLink {

  def apply(id: String,
    click: (AjaxRequestTarget) => Unit,
    err: (AjaxRequestTarget) => Unit)(implicit asettings: MSAjaxSettings): MSAjaxLink[_] =
    new MSAjaxLink(id) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
//	  asettings.aclList += BlockingAjaxCallListener()
      val ajaxSettings = asettings
      var msSettings = ajaxSettings.compSet
      override def onClick(target: AjaxRequestTarget) {
        click(target)
      }
      def onError(target: AjaxRequestTarget) {
        err(target)
      }
    }
  
  def apply(id: String,
    click: (AjaxRequestTarget) => Unit,
    err: (AjaxRequestTarget) => Unit,
    cont: MarkupContainer)(implicit asettings: MSAjaxSettings): MSAjaxLink[_] = {
    val res = apply(id, click, err)(asettings)
    cont add res
      res
      }

  def apply(id: String,
    click: (AjaxRequestTarget) => Unit,
    cont: MarkupContainer)(implicit asettings: MSAjaxSettings): MSAjaxLink[_] = {
    val res = apply(id, click, (t: AjaxRequestTarget) => {})(asettings)
    cont add res
      res
    }
 
 
  def apply(id: String,
    click: (AjaxRequestTarget) => Unit)(implicit asettings: MSAjaxSettings): MSAjaxLink[_] =
    apply(id, click, (t: AjaxRequestTarget) => {})(asettings)
      
  def apply(id: String, click: (AjaxRequestTarget) => Unit, err: (AjaxRequestTarget) => Unit, container: MarkupContainer, toolTip: String)(implicit asettings: MSAjaxSettings): MSAjaxLink[_] = {
   val msal = apply(id, click, err, container)(asettings)
    if(toolTip != null){ 
      msal.add(new AttributeModifier("data-tooltip", toolTip))
      if (id == "saveFilterCreteria" || id == "orderSchemaBtnDis" || id == "orderSchemaBtn" || id == "orderSchemaBtnGreen" || id == "orderSchemaBtnRed")
        msal.add(new AttributeModifier("class", "tooltipLeftClass"))
      else msal.add(new AttributeModifier("class", "tooltipClass"))
//      if(id == "saveFilterCreteria")msal.add(new AttributeModifier("class","tooltipLeftClass")) else msal.add(new AttributeModifier("class","tooltipClass"))
      }
    container.add(msal)
    msal   
	      }
	    
  def apply(id: String, click: (AjaxRequestTarget) => Unit, err: (AjaxRequestTarget) => Unit, msgKey: String, rootWebPage: RootWebpage)(implicit settings: MSCompSettings): MSAjaxLink[_] = {
    val res = apply(id, click, err)(settings)
    if(msgKey != null && msgKey.trim.nonEmpty && rootWebPage != null) res.ajaxSettings.aclList.+=(ConfirmationListener(rootWebPage, msgKey))
	    res
    }

  def apply(id: String, click: (AjaxRequestTarget) => Unit, err: (AjaxRequestTarget) => Unit, 
      container: MarkupContainer, msgKey: String = null, rootWebPage: RootWebpage = null, toolTip: String = null)(implicit settings: MSCompSettings): MSAjaxLink[_] = {
	val msal = apply(id, click, err, msgKey, rootWebPage)(settings)
    if(toolTip != null){ 
      msal.add(new AttributeModifier("data-tooltip", toolTip))
      msal.add(new AttributeModifier("class","tooltipClass"))
    }
    container.add(msal)
    msal
  }

  def apply(id: String, click: (AjaxRequestTarget) => Unit, err: (AjaxRequestTarget) => Unit, cmsg: String, markupId: String)(implicit settings: MSCompSettings): MSAjaxLink[_] = {
    def acl = new AjaxCallListener {
      override def getPrecondition(comp: Component): CharSequence =
        " if((( document.getElementById('" + markupId + "')!= null " +
              "&& !document.getElementById('" + markupId + "').disabled " +
              " )) " + "&& !confirm('" + cmsg + "')" +
              " ) " +
              " {return false;}"
    }
    
    val res = apply(id, click, err) (MSAjaxSettings(acl, settings)) 
    res
  }
  
  def apply(id: String, click: (AjaxRequestTarget) => Unit, err: (AjaxRequestTarget) => Unit, 
      container: MarkupContainer, cmsg: String, markupId: String, toolTip: String)(implicit settings: MSCompSettings): MSAjaxLink[_] = {
	val msal = apply(id, click, err, cmsg, markupId)(settings)
    if(toolTip != null && toolTip.nonEmpty){ 
      msal.add(new AttributeModifier("data-tooltip", toolTip))
      msal.add(new AttributeModifier("class","tooltipClass"))
    }
    container.add(msal)
    msal
  }

  def apply(id: String, click: (AjaxRequestTarget) => Unit, err: (AjaxRequestTarget) => Unit,
            toolTip: String, container: MarkupContainer)(implicit asettings: MSAjaxSettings): MSAjaxLink[_] = {
    val res = apply(id, click, err)(asettings)
    if (toolTip != null && toolTip.nonEmpty) {
      res.add(new AttributeModifier("data-tooltip", toolTip))
      res.add(new AttributeModifier("class", "tooltipClass"))
    }

    container add res

    res
  }
}


  
abstract class MSAjaxLink[T](id: String)
  extends AjaxLink[T](id) with MSUpdateAttribs {
  implicit val ajaxSettings: MSAjaxSettings

  override def updateAjaxAttributes(attributes: AjaxRequestAttributes) {
    super.updateAjaxAttributes(attributes)
    attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
    updateAjaxAttribs(attributes)
}

}