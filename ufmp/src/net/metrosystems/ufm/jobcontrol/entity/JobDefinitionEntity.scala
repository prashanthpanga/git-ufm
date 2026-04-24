package net.metrosystems.ufm.jobcontrol.entity
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.persistence.Persistable

@serializable
case class JobDefinitionEntity (var jobDefinitionId: Int
								,var reportName : String
			) extends Persistable[JobDefinitionEntity] with StateChange {

	val tablename = ""

}