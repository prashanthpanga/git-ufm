package net.metrosystems.ufm.project.entity

import scala.annotation.serializable
import java.util.Date

@serializable
case class InitialProjectEntity(var _new: Boolean=true,
									  var open: Boolean=true,
									  var inWork: Boolean=true,
									  var inPrep: Boolean=true,
									  var closed: Boolean=false,
									  var selDay: Date=null,
									  var proName: String="" ) {
} //end of the InitialProjectEntity
