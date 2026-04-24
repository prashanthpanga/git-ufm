package net.metrosystems.base.web.behavior

import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.Component
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.markup.head.OnLoadHeaderItem

class IFrameBehavior extends AbstractDefaultAjaxBehavior {

  def respond(target : AjaxRequestTarget){
	
	}
  
  override def renderHead(comp: Component, response: IHeaderResponse) {
	super.renderHead(comp, response)
	  val str = """
	    
			  	$('body').delegate('a[id=mainmenu_Reports_box]' , 'hover' , function(event){
			  		var url = location.protocol + '//' + location.host + location.pathname
			  		var path = location.pathname 
			  		if (path.lastIndexOf("ufmplus") > -1){
			  			var index = path.lastIndexOf("ufmplus");
			  			path = path.substring(0,index+7)
			  		}	
			  		var reportBoxpath =  path + '/wicket/bookmarkable/net.metrosystems.ufm.common.reportbox.ReportBoxScreen'
			  		var reportBoxUrl = location.protocol + '//' + location.host + reportBoxpath
                	if( event.type === 'mouseenter' ){
	               	   	$('a[id=mainmenu_Reports_box]').append( ' <div id=cdiv><iframe wicket:id=miframe id=myframe height=150px width=600px scrolling=auto frameborder=0></iframe></div>  ' );
			  			$('a[id=mainmenu_Reports_box]').parents('div#headercols').find('div#left').css('position','static')
			  			$('a[id=mainmenu_Reports_box]').parents('div#menu').find('div#leftcorner').css('position','static')
			  			$('div[id=cdiv] > iframe[id=myframe]').attr("src" , reportBoxUrl);
			  			$('div[id=cdiv]').show();
                	}
                	else{
			  			$('a[id=mainmenu_Reports_box]').parents('div#headercols').find('div#left').css('position','relative')
			  			$('a[id=mainmenu_Reports_box]').parents('div#menu').find('div#leftcorner').css('position','relative')
                	   	$('div[id=cdiv]').hide();
                	   	$('div[id=cdiv]').remove();
                	}
	    
                });
			  		
			  	"""
	   	
	  response.render(OnLoadHeaderItem.forScript(str))
	  
    }
  
}