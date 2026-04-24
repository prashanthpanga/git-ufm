package net.metrosystems.base.web.menu

import java.io.Serializable

import scala.annotation.serializable

import org.apache.wicket.Page
import org.apache.wicket.request.mapper.parameter.PageParameters
//Target window is defined as Option[Tuple3] for pop up settings to contain windowName, height and width
@serializable
class WWSMenuItemLink(val key: String, val clsToLoad: java.lang.Class[Page], 
     val pageParam: Option[PageParameters], val targetwindow:Option[Tuple3[String, Int, Int]] = None )
  extends WWSMenuItem() with Serializable {
  def this(key: String, clsToLoad: java.lang.Class[Page]) = this( key, clsToLoad, None)
  def this(key: String) = this( key, null, None)
  
}