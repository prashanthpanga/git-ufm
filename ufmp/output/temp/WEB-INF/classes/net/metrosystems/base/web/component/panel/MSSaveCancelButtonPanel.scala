package net.metrosystems.base.web.component.panel
import net.metrosystems.base.util.UFMLogger._
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxFallbackLink
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.behavior._
/**
 * This class creates some common behavior for save/cancel
 * buttons
 */
abstract class MSSaveCancelButtonPanel(id: String) extends MSButtonPanel(id) {
  def buttonSave: MSAjaxLink[_]
  /**define f10  function**/
  def f10callbackFN = (target: AjaxRequestTarget) => {
    log.trace("f10 processed ...")
    target.focusComponent(buttonSave)
    if (buttonSave.getParent() != null) {
      target.add(buttonSave.getParent())
    }
    buttonSave.onClick(target)
    log.trace(" ended f10 processing ...")
  }

  override def onInitialize() {
	getPage().add(KeyBehavior(121, f10callbackFN))
    super.onInitialize()
  }
}