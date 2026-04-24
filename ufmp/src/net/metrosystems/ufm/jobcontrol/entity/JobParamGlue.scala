package net.metrosystems.ufm.jobcontrol.entity

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import java.sql.ResultSet
import net.metrosystems.base.util.StateChangeType
import java.sql.CallableStatement
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import java.sql.SQLException

@serializable
class JobParamGlue () extends DBGlue[JobParamEntity] {

  log.debug("call JabParamGlue")

  def defaultMapping = (rs: ResultSet) => new JobParamEntity(  rs.getInt("job_plan_id")
		  													  ,rs.getInt("job_plan_params_id")
                                                              , rs.getString("param_name")
                                                              , rs.getString("param_type")
                                                              , rs.getInt("param_value_n")
                                                              , rs.getString("param_value_c")
                                                              , rs.getDate("param_value_d")
                                                              , rs.getString("param_value")
                                                              )
  
  def load(id: Int) = loadAll.head
  def loadAll = {loadJobParam()}

  def save() = {}
  def save(entityList: List[JobParamEntity]) = {
    //first check for updates to do 
    entityList.foreach(a => if(a.getChangeType == StateChangeType.UPDATE) update(a) )
  }

  def update(entity: JobParamEntity) = {
    			  
    _save("""UPDATE zb_t_job_plan_params 
    		SET param_value_n = ?
    			, param_value_c = ?
    			, param_value_d = ?
    		WHERE job_plan_params_id = ?
    	  """,List(entity.paramValueN
    			  , entity.paramValueC
    			  , entity.paramValueD
    			  , entity.jobParamId
    	  	))
   // reset change type to none so that during the next saving the entity will not be saved again.
   entity.resetChangeType
  }
  def save(entity: JobParamEntity) = {}  
  
  def loadJobParam() : List[JobParamEntity] = {
    // just load all parameters
    _load("""SELECT job_plan_id job_plan_id
    		, job_plan_params_id job_plan_params_id
    		, param_name param_name
    		, param_type param_type
    		, param_value_n param_value_n
    		, param_value_c param_value_c
    		, param_value_d param_value_d
    		, '' param_value
    		FROM ZB_T_JOB_PLAN_PARAMS
    	""", Nil)
    
  }
  
  def loadJobDefaultParam(entity: JobConfigEntity) : List[JobParamEntity] = {
    // load all parameters for a jobDefinitionId
    // deliver back entities where jobPlanId and JobParamsId = -1 as those have to be set 
    // when storing them for a specific job 
    _load("""SELECT -1 job_plan_id
    		, -1 job_plan_params_id
    		, param_name param_name
    		, param_type param_type
    		, param_value_n param_value_n
    		, param_value_c param_value_c
    		, param_value_d param_value_d
    		, '' param_value
    		FROM ZB_T_JOB_DEFINITION_PARAMS
    		WHERE job_definition_id = ?
    	""",List(entity.jobDefinitionId))
  }
  
  def createNewJobPlanParams(entityList: List[JobParamEntity]) : Boolean = {
    var errorHappened = false
    entityList.foreach(p => {
      if (!createNewJobPlanParam(p)) errorHappened=false
    })
    if (errorHappened) false else true  
  }
   
  def createNewJobPlanParam(entity: JobParamEntity) : Boolean = {
		var newJobParamId = -1
		val con = RootApp.datasource.getConnection()
        var stmt: CallableStatement = con.prepareCall("{? = call zb700k01.create_job_param(?, ?, ?, ?, ?, ?)}")

        try {
           	// set return value
        	stmt.registerOutParameter(1,java.sql.Types.INTEGER)
        	// set the input values 
        	stmt.setInt(2, entity.jobPlanId)
        	stmt.setString(3, entity.paramName)
        	stmt.setString(4, entity.paramType)
        	stmt.setInt(5, entity.paramValueN)
        	stmt.setString(6, entity.paramValueC)
        	stmt.setDate(7, DateUtil.toSqlDate(entity.paramValueD))

        	/* Execute the procedure call */
        	stmt.executeQuery();
        	newJobParamId = stmt.getInt(1)
        	entity.jobParamId = newJobParamId
        	newJobParamId
		} catch {
			case sqlE:SQLException => { 
				newJobParamId = -1
				log.error("Creation of new Parameter for Job - New JOB_PLAN_ID / JOB_PLAN_PARAMS_ID: " + entity.jobPlanId + " / "+newJobParamId+": ",sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				newJobParamId = -1
				log.error("Creation of new Parameter for Job - New JOB_PLAN_ID / JOB_PLAN_PARAMS_ID: " + entity.jobPlanId + " / "+newJobParamId+": ",e) 
				throw e
			}						
		} finally {
		  if(stmt != null)stmt.close()
		  if(con != null)con.close()
		  log.debug("End of creation of new Parameter for Job - New JOB_PLAN_ID / JOB_PLAN_PARAMS_ID: " + entity.jobPlanId + " / "+newJobParamId)
		}//end of try
		if (newJobParamId == -1) false else true  	    
  }
  
}
