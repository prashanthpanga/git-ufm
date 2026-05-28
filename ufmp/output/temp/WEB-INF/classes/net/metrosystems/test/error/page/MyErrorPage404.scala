package net.metrosystems.test.error.page

import org.apache.wicket.markup.html.WebPage
import org.apache.wicket.markup.html.basic.Label
import org.apache.wicket.request.component.IRequestablePage

import net.metrosystems.base.util.UFMLogger.log

class MyErrorPage404 extends WebPage with IRequestablePage {
	log.debug("creating MyErrorPage404")   
  this.add(new Label("404", "My error page not found!"))
	log.debug("creating MyErrorPage404 done...")
}//end of ErrorPage404