package net.metrosystems.ufm.template.entity
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.persistence.Persistable
import java.util.Date

@serializable
case class TemplateTableEntity (var templateInt: Int
            , var templateString: String
            , var templateBoolean: Boolean
            , var templateDate: Date
			) extends Persistable[TemplateTableEntity] with StateChange {

	val tablename = ""

}