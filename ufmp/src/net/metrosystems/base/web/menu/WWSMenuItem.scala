package net.metrosystems.base.web.menu

import scala.annotation.serializable

import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.Page

object WWSMenuItem {

  def apply(key: String): WWSMenuItem = {
    new WWSMenuItemLink(key)
  }

  def apply[V <: Page](key: String, clsToLoad: java.lang.Class[V]): WWSMenuItem = {
    new WWSMenuItemLink(key, clsToLoad.asInstanceOf[java.lang.Class[Page]])
  }
//Target window is defined as Option[Tuple3] for pop up settings to contain windowName, height and width
  def apply[V <: Page](key: String, clsToLoad: java.lang.Class[V],  
      pageParam: PageParameters = new PageParameters(),target:Option[Tuple3[String, Int, Int]] = None): WWSMenuItem = {
    if(target.isDefined){   
        new WWSMenuItemLink(key, clsToLoad.asInstanceOf[java.lang.Class[Page]], Option(pageParam), target)
    }else{
        new WWSMenuItemLink(key, clsToLoad.asInstanceOf[java.lang.Class[Page]], Option(pageParam))
    }
  }
  
  def apply(key: String, subMenuList: List[WWSMenuItem]): WWSMenuItem = {
    WWSMenuItemList(key, subMenuList)
  }

  def apply(key: String,  pageParam: Option[PageParameters]): WWSMenuItem = {
      new ExternalURLink(key, pageParam)
   
  }
  
}

class WWSMenuItem() extends Serializable {
  //def isAllowed(roles: Int) = (roles) == necessaryRole
}