package net.metrosystems.base.web.component.util

import org.apache.wicket.Component
object  MSCompOnInitialize{
  implicit val defOnInit = ()=>{}
}


/**
 * trait to configure Component on Startup
 * 
 * It extends Compnent and does NOT use self type (this :Component => ...),
 * because onInitialize is protected - so only extends work
 */
trait MSCompOnInitialize extends Component{
	  
	def onInit():Unit 
	
	override def onInitialize() = {
	  super.onInitialize
	  onInit()
	}
}