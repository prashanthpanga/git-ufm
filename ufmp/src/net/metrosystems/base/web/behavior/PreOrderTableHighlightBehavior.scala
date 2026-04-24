package net.metrosystems.base.web.behavior

import org.apache.wicket.Component
import org.apache.wicket.ajax.{AbstractDefaultAjaxBehavior, AjaxRequestTarget}
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.markup.head.OnDomReadyHeaderItem

/**
 * The table tbody row gets highlighted onHover ... .
 * Give as selector either #idname for an id  
 * ( or  .classname for a class to identify ).
 */

/**
 * Tobias Dols:
 * Added Highlighting when Tabbing through the input frames with class inputmfr.
 * The second parent of this inputmfr class must be selected when highlighting.
 */
class PreOrderTableHighlightBehavior(selector: String) extends AbstractDefaultAjaxBehavior {

  def respond(target: AjaxRequestTarget) {
  }

  override def renderHead(comp: Component, response: IHeaderResponse) {
val str = """
	$("""" + selector + """").find("tr").filter(
		function( index ) {
			return (this.parentNode.nodeName != "TFOOT" && this.parentNode.nodeName != "THEAD");
		}).mouseenter(function() {
			$(this).addClass("highlight");
      $(this).nextAll("tr").addClass("highlight");
      $(this).prevAll("tr").addClass("highlight");
		});
	
	$("""" + selector + """").find("tr").filter(
		function( index ) {
			return (this.parentNode.nodeName != "TFOOT" && this.parentNode.nodeName != "THEAD");
		}).mouseleave(function() {
			$(this).removeClass("highlight");
      $(this).nextAll("tr").removeClass("highlight");
      $(this).prevAll("tr").removeClass("highlight");
		});
"""
    response.render(OnDomReadyHeaderItem.forScript(str))
  }
} 


