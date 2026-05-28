package net.metrosystems.base.web.behavior

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.Component
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.markup.head.OnLoadHeaderItem

class TooltipBehavior(id:String , toolTip:String,toolTipClass:String = "tooltipClass") extends AbstractDefaultAjaxBehavior {

  def respond(target : AjaxRequestTarget){
	
	}
	
	override def renderHead(comp: Component, response: IHeaderResponse) {
	super.renderHead(comp, response)
	  val str = 
	  """
	  $(document).ready( function(event){
	    
			  if($(' """ + id + """ ').parent().is("span")){
			  	$(' """ + id + """ ').parent().attr("id" , "spantip");
			  }
			  else{
			  	$(' """ + id + """ ').wrap('<span id="spantip"></span>');
			  }

			  if($('span[id=spantip]').find(' """ + id + """ ').is("input:disabled"))
			  {
			  	$('span[id=spantip]').find(' """ + id + """ ').parent().attr( "data-tooltip", ' """ + toolTip + """ ' );
			  	$('span[id=spantip]').find(' """ + id + """ ').parent().addClass('"""+toolTipClass+"""');
			  }
			  	
			  $('span[id=spantip]').hover(function(){
			  		$('span[id=spantip]').find(' """ + id + """ ').parent().attr( "data-tooltip", ' """ + toolTip + """ ' );
			  		$('span[id=spantip]').find(' """ + id + """ ').parent().addClass('"""+toolTipClass+"""');
				},
				function(){
			  		if(!$('span[id=spantip]').find(' """ + id + """ ').is("input:disabled")){
			  			$('span[id=spantip]').find(' """ + id + """ ').parent().removeAttr("data-tooltip");
			  			$('span[id=spantip]').find(' """ + id + """ ').parent().removeClass('"""+toolTipClass+"""');
			  		}
			  	}
			  );
	  });	
    			
	  """
			  			
      response.render(OnLoadHeaderItem.forScript(str))
	  
	}
  
}