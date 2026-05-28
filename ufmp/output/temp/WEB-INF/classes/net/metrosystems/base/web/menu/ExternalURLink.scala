package net.metrosystems.base.web.menu

import scala.annotation.serializable

import org.apache.wicket.request.mapper.parameter.PageParameters


@serializable
class ExternalURLink( val key: String, 
    val pageParams: Option[PageParameters]) extends WWSMenuItem() {

    
  /**
   * only udsed in case of SERIALISATION-  so DO NOT USE!!
   * Instead use the Compainion Objects apply  ...
   */
//  def this() = this("none", Nil, 0)
    
}