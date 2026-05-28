package net.metrosystems.base.web.behavior

import org.apache.wicket.Component
import org.apache.wicket.ajax.{AbstractDefaultAjaxBehavior, AjaxRequestTarget}
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.markup.head.OnDomReadyHeaderItem



object TableClickSelectionBehavior{
/*
	def getJS(selector: String) = """
			jQuery("body").on("mousedown", """" + selector + """", function(event){
			if(jQuery(this).parents('tr').attr('id') != "noSelAndHighlight") {
			jQuery( """"+selector+"""").removeClass('selected');
			jQuery(this).addClass('selected');
			}
			})"""
*/			
   def getJS(selector: String) = """
		$(""""+selector+"""").find("tr:not(#noSelAndHighlight)").click(function() {
			$(""""+selector+"""").find(".selected").removeClass("selected");
			$(".highlight").removeClass("highlight");
			$(this).addClass("selected");
		});
	
		$(""""+selector+"""").find("tr#noSelAndHighlight").click(function() {
			//$(".selected").not(this).removeClass("selected");
			$(""""+selector+"""").find(".selected").removeClass("selected");
			$(this).removeClass("highlight");
			$(this).prevAll("tr:not(#noSelAndHighlight):first").addClass("selected");
			$(this).prevAll("tr:not(#noSelAndHighlight):first").click();
		});
   """

  def apply(selector: String) = new TableClickSelectionBehavior(selector)
}

/**
 * This behavior changes a table row class to selected onClick.
 * Give as selector either #idname for an id
 * ( or  .classname for a class to identify ).
 */
class TableClickSelectionBehavior(selector: String) extends AbstractDefaultAjaxBehavior {

  def respond(target: AjaxRequestTarget) {
  }
  
  // bound via delegete because of AJAX - if a element got reloaded, the delegate rebinds the updated element ...

  //val getJS = TableClickSelectionBehavior.getJS(selector+" tr ") 
  val getJS = TableClickSelectionBehavior.getJS(selector) 
    
   

  override def renderHead(comp: Component, response: IHeaderResponse) {
    super.renderHead(comp, response)
    response.render(OnDomReadyHeaderItem.forScript(getJS))
  }
}

