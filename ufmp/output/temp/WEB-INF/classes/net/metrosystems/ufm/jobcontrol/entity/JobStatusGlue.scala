package net.metrosystems.ufm.jobcontrol.entity

import java.sql.Connection
import java.sql.ResultSet
import java.sql.SQLException
import java.sql.Types
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.persistence.DBGlue
import java.sql.CallableStatement
import net.metrosystems.base.web.RootApp

@serializable
class JobStatusGlue () extends DBGlue[JobStatusEntity] {

  log.debug("call OSGroupGlue")

  def defaultMapping = (rs: ResultSet) => new JobStatusEntity(  rs.getInt("job_definition_id")
		  													  , rs.getInt("job_plan_id")
		  													  , rs.getInt("job_schedule_id")
                                                              , rs.getString("report_name")
                                                              , rs.getString("runtime")
                                                              , rs.getBoolean("run_on_mon")
                                                              , rs.getBoolean("run_on_tue")
                                                              , rs.getBoolean("run_on_wed")
                                                              , rs.getBoolean("run_on_thu")
                                                              , rs.getBoolean("run_on_fri")
                                                              , rs.getBoolean("run_on_sat")
                                                              , rs.getBoolean("run_on_sun")
                                                              , rs.getTimestamp("next_run")
                                                              , rs.getTimestamp("last_run")
                                                              , rs.getInt("failure")
                                                              , rs.getString("failure_text")
                                                              )
  
  def load(id: Int) = loadAll.head
  def loadAll = {loadJobStatus()}
  // Screen only shows data and has only the possibility to execute a job but not changing jobs
  def save() = {}
  def update(entity: JobStatusEntity) = {}
  def save(entity: JobStatusEntity) = {} 
  
  def loadJobStatus() : List[JobStatusEntity] = {
    // just load all currently scheduled jobs
    _load("""SELECT
    		  def.job_definition_id job_definition_id
    		, plan.job_plan_id job_plan_id
    		, sched.job_schedule_id job_schedule_id
    		, def.name report_name
    		, plan.run_time runtime
    		, plan.run_on_mon run_on_mon
    		, plan.run_on_tue run_on_tue
    		, plan.run_on_wed run_on_wed
    		, plan.run_on_thu run_on_thu
    		, plan.run_on_fri run_on_fri
    		, plan.run_on_sat run_on_sat
    		, plan.run_on_sun run_on_sun
    		, sched.next_run next_run
    		, sched.last_run last_run
    		, sched.failure failure
    		, sched.failure_text failure_text
    		FROM ZB_T_JOB_DEFINITION def
    			, ZB_T_JOB_PLAN plan
    			, ZB_T_JOB_SCHEDULE sched
    		WHERE def.job_definition_id = plan.job_definition_id
    		AND plan.job_plan_id = sched.job_plan_id
""", Nil)
    
  }
 
  def executeJob(entity: JobStatusEntity) : Boolean = {
		var isSuccess = false 
		val con = RootApp.datasource.getConnection()
        var stmt: CallableStatement = con.prepareCall("{call zb700k01.schedule_job(?, ?, ?)}")

        try {			
        	/* set the input values */
        	stmt.setInt(1, entity.jobPlanId)
        	stmt.setInt(2, entity.jobScheduleId)
        	// 0 = value for column LAST_RUN and NEXT_RUN will not be updated
        	// this is so because this method shall trigger an extra run which should not interfer 
        	// with the normal scheduling timings! 
        	stmt.setInt(3, 0)   

        	/* Execute the procedure call */
        	stmt.execute();
			isSuccess = true
		} catch {
			case sqlE:SQLException => { 
				isSuccess = false
				log.error("Execution of Job with JOB_PLAN_ID "+ entity.jobPlanId +" failed! ",sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				isSuccess = false
				log.error("Execution of Job with JOB_PLAN_ID "+ entity.jobPlanId +" failed! ",e) 
				throw e
			}						
		} finally {
		  if(stmt != null)stmt.close()
		  if(con != null)con.close()
		  log.debug("Execution of JOB_PLAN_ID : status:" + isSuccess)
		}//end of try
		isSuccess  	    
  }
}