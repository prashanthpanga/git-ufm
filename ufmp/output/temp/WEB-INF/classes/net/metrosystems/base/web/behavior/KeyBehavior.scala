package net.metrosystems.base.web.behavior

import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes

object KeyBehavior {
  def getDefaultCondition(keycode: Int) = { " Wicket.Event.keyCode(attrs.event) == " + keycode }
  def apply(keycode: Int, callBackFunct: (AjaxRequestTarget) => Unit): KeyBehavior =
    new KeyBehavior(getDefaultCondition(keycode), callBackFunct)
  /* WARNING - if you use a String instead of a number, ALL KeyEvents will fire !!!
   * You have to give a complete condition if you use a */
  def apply(condition: String, callBackFunct: (AjaxRequestTarget) => Unit) = new KeyBehavior(condition, callBackFunct)
}

/**
 * key codes:
 * f7: 118; f8: 119, f10: 121, tab: 9, return: 13
 */
private[behavior] class KeyBehavior(condition: String, callBackFunct: (AjaxRequestTarget) => Unit) extends AjaxEventBehavior("keydown") {

  override def updateAjaxAttributes(attributes: AjaxRequestAttributes) {

    super.updateAjaxAttributes(attributes);
    
    attributes.getAjaxCallListeners().add(BlockingAjaxCallListener());
    val listener = new AjaxCallListener() {
      // the $('#target').focus(); is done to change the focus. So when user handles e.g. dropdownbox and presses F8, it shall work 
      // as expected, because the focus has changed before F8 ... 
      override def getPrecondition(component: Component): CharSequence = {
        val str = " var oklnk = document.getElementById('ok');" +
          " if ( Wicket.Event.keyCode(attrs.event) == 119 && !(oklnk == null) ) oklnk.focus();" +
          " if ( " + condition + " ) {" +
          "    return true;" +
          " } else { " +
          "    return false;" +
          " }"
        //println(str)
        str
      }
    };
    attributes.getAjaxCallListeners().add(listener);

    //    // Append the pressed keycode to the ajaxrequest - if needed 
/*
          attributes.getDynamicExtraParameters().add("var eventKeycode = Wicket.Event.keyCode(attrs.event);" +
          "return {keycode: eventKeycode};");
*/
    //whithout setting, no keyboard events will reach any inputfield
    attributes.setAllowDefault(true);
  }

  override def onEvent(target: AjaxRequestTarget) {
    //    println("call callBackFunct ...")

    //    // uncommet the following to see the pressed key ... uncomment in updateAttributes also ...
/*
     val request = RequestCycle.get().getRequest();
     val jsKeycode = request.getRequestParameters().getParameterValue("keycode").toString("");
     target.appendJavaScript("alert('from wicket ajax. you pressed'  + jsKeycode);");
     println("key pressed: " + jsKeycode)
*/
     callBackFunct(target)
  }
}


