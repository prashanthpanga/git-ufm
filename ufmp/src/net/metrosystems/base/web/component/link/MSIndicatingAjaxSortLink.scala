package net.metrosystems.base.web.component.link

//import org.apache.wicket.extensions.ajax.markup.html.IndicatingAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink

abstract class MSIndicatingAjaxSortLink[T](id : String, classType : Class[_]) extends AjaxLink[T](id) {

  var _classType = classType
  def getSortClassType = _classType
  def setSortClassType(classType : Class[_]) = _classType = classType

}