package net.metrosystems.ufm.generalparameter.entity

import java.lang.{ Boolean => JBoolean }
import net.metrosystems.base.persistence.Persistable
import scala.collection.mutable.ListBuffer

@serializable
case class InterfacesEntity(var MovieEnable: JBoolean) extends Persistable[InterfacesEntity] {

  val tablename = "c02_parameters"
  val MOVIE_RESPONSE="MOVIE_RESPONSE" 
 
   /**
   * To identify which attributes of the Interfaces are changed by user
   */
  def getChangedAttributeList(dbEntity: InterfacesEntity): String = {
    var lb : String = ""
      if (dbEntity.MovieEnable!= this.MovieEnable) {
        lb = (MOVIE_RESPONSE);   
    } //end of changed check.

    lb
  } //end of getChangedAttributeList.

  
} //end of InterfacesEntity