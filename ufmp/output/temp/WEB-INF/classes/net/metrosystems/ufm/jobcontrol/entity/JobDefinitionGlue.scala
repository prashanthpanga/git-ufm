package net.metrosystems.ufm.jobcontrol.entity


import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet

@serializable
class JobDefinitionGlue () extends DBGlue[JobDefinitionEntity] {

  log.debug("call JabParamGlue")

  def defaultMapping = (rs: ResultSet) => new JobDefinitionEntity(  rs.getInt("job_definition_id")
                                                              , rs.getString("report_name")
                                                              )
  
  def load(id: Int) = loadAll.head
  def loadAll = {loadJobDefinitions()}

  def save() = {}
  def save(entity: JobDefinitionEntity) = {}

 def loadJobDefinitions() : List[JobDefinitionEntity] = {
    // just load all report definitions
    _load("""SELECT job_definition_id job_definition_id
    		, name report_name
    		FROM zb_t_job_definition
    	""", Nil)
    
  }
}
