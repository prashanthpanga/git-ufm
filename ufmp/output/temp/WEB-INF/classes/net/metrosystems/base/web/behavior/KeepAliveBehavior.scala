package net.metrosystems.base.web.behavior
import org.apache.wicket.ajax.AbstractAjaxTimerBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.util.time.Duration

class KeepAliveBehavior(noOfMinutes: Int) extends AbstractAjaxTimerBehavior(Duration.minutes(noOfMinutes)){
  override   def onTimer( target: AjaxRequestTarget) {
    // prevent wicket changing focus
    target.focusComponent(null);
  }
}