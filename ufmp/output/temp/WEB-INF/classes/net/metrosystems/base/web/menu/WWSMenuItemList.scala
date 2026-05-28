package net.metrosystems.base.web.menu
import java.io.Serializable

import scala.reflect.BeanProperty
import scala.SerialVersionUID

object WWSMenuItemList {
  def apply( caption: String,  subMenuList: List[WWSMenuItem]) = 
    new WWSMenuItemList(caption, subMenuList)
}

@serializable
class WWSMenuItemList( val caption: String, val subMenuList: List[WWSMenuItem])
  extends WWSMenuItem() {

	
  /**
   * only udsed in case of SERIALISATION-  so DO NOT USE!!
   * Instead use the Compainion Objects apply  ...
   */
//  def this() = this("none", Nil, 0)
	
}