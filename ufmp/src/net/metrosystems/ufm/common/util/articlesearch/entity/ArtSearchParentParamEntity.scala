package net.metrosystems.ufm.common.util.articlesearch.entity

import scala.annotation.serializable
import java.util.Date

/**
 * To carry the parameters of a search parent.
 */
@serializable
case class ArtSearchParentParamEntity (var className: String, var puar: Int) {
  var parentParam:Option[Any] = None
  var dt:Date = new Date()
}	  
