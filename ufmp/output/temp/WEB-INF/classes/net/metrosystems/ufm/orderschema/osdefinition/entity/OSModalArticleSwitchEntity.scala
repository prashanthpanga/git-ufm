package net.metrosystems.ufm.orderschema.osdefinition.entity

import scala.annotation.serializable

import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.{StateChange, StateChangeType}

@serializable
case class OSModalArticleSwitchEntity (var dbCase: Int
									, var defId: Int
									, var defGrpId: Int
									, var bez : String) 
    								extends Persistable[OSModalArticleSwitchEntity] with StateChange{
  
	val tablename = ""

	/** To set the required change type */
	override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state }//end of setChangeType
    
}