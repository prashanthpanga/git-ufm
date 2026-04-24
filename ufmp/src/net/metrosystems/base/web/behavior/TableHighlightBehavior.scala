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
class TableHighlightBehavior(selector: String) extends AbstractDefaultAjaxBehavior {

  def respond(target: AjaxRequestTarget) {
  }

  override def renderHead(comp: Component, response: IHeaderResponse) {
    
    /*val str = """
    		$('body').delegate( '""" + selector + """  > tbody > tr ', 'hover', function(event){
    		if ($(this).attr('id') != "noSelAndHighlight"){
    			 	if( event.type === 'mouseenter' )  
				        $(this).addClass("highlight");
				    else
				        $(this).removeClass("highlight");
    		}
				});
    			$('body').delegate( '""" + selector + """ > tr ', 'hover', function(event){
    		if ($(this).attr('id') != "noSelAndHighlight"){
    			 	if( event.type === 'mouseenter' )  
				        $(this).addClass("highlight");
				    else
				        $(this).removeClass("highlight");
    		}
				});
    			$('body').delegate( '""" + selector + """ input.inputdefault', 'focus', function(event){
    				if($(this).parents('tr').attr('id') != "noSelAndHighlight"){
    				$('""" + selector + """ ').find('tr.selected').removeClass('selected');
    				$(this).parents().eq(1).addClass('selected');
    				}
    				$(this).select()
				});"""
				*/
    					
    /*					
    val str =
      """
      jQuery('body').on("mouseenter","""" + selector + """ tbody", function(event){    		
      	if (jQuery(this).attr('id') != "noSelAndHighlight"){
    		if( event.type === 'mouseenter' )  
			    jQuery(this).addClass("highlight");
			else
			    jQuery(this).removeClass("highlight");
  }
      });
      jQuery('body').on("mouseenter","""" + selector + """ tr", function(event){    		
      	if (jQuery(this).attr('id') != "noSelAndHighlight"){
    	 	if( event.type === 'mouseenter' )  
		        jQuery(this).addClass("highlight");
		    else
		        jQuery(this).removeClass("highlight");
} 
		});
      
      jQuery('body').on("focus", " """ + selector + """ input.inputdefault ", function(event){
    				if(jQuery(this).parents('tr').attr('id') != "noSelAndHighlight"){
    					jQuery('""" + selector + """ ').find('tr.selected').removeClass('selected');
    					jQuery(this).parents().eq(1).addClass('selected');
    				}
    				jQuery(this).select()
				});
    				
      """
    	*/
/*  	
    val str = """
      jQuery('body').on("mouseenter","""" + selector + """ tbody", function(event){if (jQuery(this).attr('id') != "noSelAndHighlight"){ jQuery(this).addClass("highlight");}});
      jQuery('body').on("mouseenter","""" + selector + """ tr", function(event){if (jQuery(this).attr('id') != "noSelAndHighlight"){jQuery(this).addClass("highlight");}});
      jQuery('body').on("mouseleave","""" + selector + """ tbody", function(event){if (jQuery(this).attr('id') != "noSelAndHighlight"){jQuery(this).removeClass("highlight");}});
      jQuery('body').on("mouseleave","""" + selector + """ tr", function(event){if (jQuery(this).attr('id') != "noSelAndHighlight"){jQuery(this).removeClass("highlight");}});
            jQuery('body').on("focus", " """ + selector + """ input.inputdefault ", function(event){
            if(jQuery(this).parents('tr').attr('id') != "noSelAndHighlight"){
            	jQuery("""" + selector + """").find('tr.selected').removeClass('selected');
            	jQuery(this).parents().eq(1).addClass('selected');
            }
            jQuery(this).select();
      });
      """
*/
val str = """
	$("""" + selector + """").find("tr").filter(
		function( index ) {
			return (this.parentNode.nodeName != "TFOOT" && this.parentNode.nodeName != "THEAD");
		}).mouseenter(function() {
			$(this).addClass("highlight");
		});
	
	$("""" + selector + """").find("tr").filter(
		function( index ) {
			return (this.parentNode.nodeName != "TFOOT" && this.parentNode.nodeName != "THEAD");
		}).mouseleave(function() {
			$(this).removeClass("highlight");
		});
"""
  	
  	
  	
//      jQuery('body').on("mousedown", """" + selector + """ tr", function(event){
//      	if(jQuery(this).parents('tr').attr('id') != "noSelAndHighlight"){
//            jQuery("""" + selector + """").find('tr.selected').removeClass('selected');              
//            jQuery(this).addClass('selected');
//        }
//      });
            	
    response.render(OnDomReadyHeaderItem.forScript(str))
  }
} 


