package net.metrosystems.ufm.jobcontrol.entity

import java.sql.Connection
import java.sql.ResultSet
import java.sql.SQLException
import java.sql.Types
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import java.sql.CallableStatement
import net.metrosystems.base.util.DateUtil
import java.util.Date
import java.util.Calendar

@serializable
class JobConfigGlue () extends DBGlue[JobConfigEntity] {

  log.debug("call JobConfigGlue")

  def defaultMapping = (rs: ResultSet) => new JobConfigEntity(  rs.getInt("job_definition_id")
		  													  , rs.getInt("job_plan_id")
                                                              , rs.getString("report_name")
                                                              , rs.getString("runtime")
                                                              , rs.getBoolean("run_on_mon")
                                                              , rs.getBoolean("run_on_tue")
                                                              , rs.getBoolean("run_on_wed")
                                                              , rs.getBoolean("run_on_thu")
                                                              , rs.getBoolean("run_on_fri")
                                                              , rs.getBoolean("run_on_sat")
                                                              , rs.getBoolean("run_on_sun")
                                                              , rs.getString("email_to")
                                                              , rs.getString("email_cc")
                                                              , rs.getBoolean("data_as_attachment")
                                                              , rs.getString("filename")
                                                              )
  
  def load(id: Int) = loadAll.head
  def loadAll = {loadJobConfig()}

  def save() = {}
  def save(entityList: List[JobConfigEntity]) = {
    //first check for updates to do 
    entityList.foreach(a => if(a.getChangeType == StateChangeType.UPDATE) {update(a)} )
    // check for updates in the parameter list and if something has changed, call the update method from the parameter Glue
    val jobParamGlue = new JobParamGlue()
    entityList.foreach(a => a.paramList.foreach(p => if(p.getChangeType == StateChangeType.UPDATE) jobParamGlue.update(p) ))
  }

  def save(entity: JobConfigEntity) = {
    update(entity)
    val jobParamGlue = new JobParamGlue()
    entity.paramList.foreach(p => if(p.getChangeType == StateChangeType.UPDATE) jobParamGlue.update(p) )    
  }  

  
  def update(entity: JobConfigEntity) = {
    _save("""UPDATE zb_t_job_plan SET run_time = ? 
    		,run_on_mon = ?
    		,run_on_tue = ?
    		,run_on_wed = ?
    		,run_on_thu = ?
    		,run_on_fri = ?
    		,run_on_sat = ?
    		,run_on_sun = ?
    		,email_to = ?
    		,email_cc = ?
    		,data_as_attachment = ?
    		,filename = ?
    		WHERE job_plan_id = ? 
    	  """,List(entity.runtime
    			  , entity.monday
    			  , entity.tuesday
    			  , entity.wednesday
    			  , entity.thursday
    			  , entity.friday
    			  , entity.saturday
    			  , entity.sunday
    			  , entity.emailTo
    			  , entity.emailCC
    			  , entity.dataAsAttachment
    			  , entity.filename
    			  , entity.jobPlanId))
    // reset change type to none so that during the next saving the entity will not be saved again.		  
    entity.resetChangeType    	

    // as runtime maybe has changed, recalculate nextRuntime for the table ZB_T_JOB_SCHEDULE
    _save("""UPDATE zb_t_job_schedule SET next_run = ? 
    		WHERE job_plan_id = ? 
    	  """,List(calculateNextRuntime(entity)
    			  , entity.jobPlanId))

  }

  def createNewJobConfig(entity: JobConfigEntity) = {
    val jobDefinitionGlue = new JobDefinitionGlue()
    val jobDefinitionId = jobDefinitionGlue.loadAll.find(e => e.reportName == entity.reportName) match {
      case Some(e) => {entity.jobDefinitionId = e.jobDefinitionId; if (saveNewJobConfig(entity) != -1) createNewJobConfigParams(entity) }
      case None => log.error("Job Definition Id not found for: "+entity.reportName)
    }
    
  }  

  def calculateNextRuntime(entity : JobConfigEntity) : java.sql.Timestamp = {
    
    // get current date and time (sysdate)
    val sysdate = new Date()
    val calCurrentDayTime = Calendar.getInstance
    calCurrentDayTime.setTime(sysdate)
    
    // create new Calendar Instance for the NextRuntime
    val calNextRuntime = Calendar.getInstance
    calNextRuntime.setTime(sysdate)

    // create a list with the entity values
    val dayColl = Map((1,entity._sunday), (2,entity._monday), (3,entity._tuesday), (4,entity._wednesday), (5,entity._thursday), (6,entity._friday), (7,entity._saturday) )
    val currDay = calCurrentDayTime.get(Calendar.DAY_OF_WEEK)
    
    var dayFound = false
    for (i <- 1 to 7) {
      var currentCounter = i + currDay
      if ( !dayFound && dayColl(if (currentCounter > 7) currentCounter-7 else currentCounter) == true ) {calNextRuntime.add(Calendar.DAY_OF_YEAR,i); dayFound = true}
    }
    
    
    
    // transform runtime to hours/minutes/seconds
    entity.runtime.split(":").zipWithIndex.foreach {
      case (value,idx) => {
        if (idx == 0) calNextRuntime.set(Calendar.HOUR_OF_DAY,value.toInt)
        if (idx == 1) calNextRuntime.set(Calendar.MINUTE,value.toInt)
        if (idx == 2) calNextRuntime.set(Calendar.SECOND,value.toInt)
      }
    }
    
    DateUtil.utilDateToSqlTimestamp(calNextRuntime.getTime())
  }
  
  def saveNewJobConfig(entity: JobConfigEntity) : Int = {
		var newJobPlanId = -1 
		val con = RootApp.datasource.getConnection()
        var stmt: CallableStatement = con.prepareCall("{? = call zb700k01.create_job(?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)}")

        
        try {
           	// set return value
        	stmt.registerOutParameter(1,java.sql.Types.INTEGER)
        	// set the input values 
        	stmt.setInt(2, entity.jobDefinitionId)
        	stmt.setString(3, entity.runtime)
        	stmt.setInt(4, if (entity.monday) 1 else 0)
        	stmt.setInt(5, if (entity.tuesday) 1 else 0)
        	stmt.setInt(6, if (entity.wednesday) 1 else 0)
        	stmt.setInt(7, if (entity.thursday) 1 else 0)
        	stmt.setInt(8, if (entity.friday) 1 else 0)
        	stmt.setInt(9, if (entity.saturday) 1 else 0)
        	stmt.setInt(10, if (entity.sunday) 1 else 0)
        	stmt.setString(11, entity.emailTo)
        	stmt.setString(12, entity.emailCC)
        	stmt.setInt(13, if (entity.dataAsAttachment) 1 else 0)
        	stmt.setString(14, entity.filename)
        	stmt.setTimestamp(15, calculateNextRuntime(entity))
        	
        	
        	log.debug("utildate: "+new Date())
        	log.debug("sqldate: "+DateUtil.getCurrentDate())
        	log.debug("sqltimestamp: "+DateUtil.utilDateToSqlTimestamp(new Date()))

        	/* Execute the procedure call */
        	stmt.executeQuery();
        	newJobPlanId = stmt.getInt(1)
        	entity.jobPlanId = newJobPlanId 
        	
		} catch {
			case sqlE:SQLException => { 
				newJobPlanId = -1
				log.error("Creation of Job failed",sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				newJobPlanId = -1
				log.error("Creation of Job failed",e) 
				throw e
			}						
		} finally {
		  if(stmt != null)stmt.close()
		  if(con != null)con.close()
		  log.debug("Creation of new Job - New JOB_PLAN_ID:" + newJobPlanId)
		}//end of try
		newJobPlanId  	    
  }

  def createNewJobConfigParams(entity: JobConfigEntity): Boolean = {
    val jobParamGlue = new JobParamGlue()
    entity.paramList = jobParamGlue.loadJobDefaultParam(entity)
    entity.paramList.foreach(p => p.jobPlanId = entity.jobPlanId)
    jobParamGlue.createNewJobPlanParams(entity.paramList)
  }
  
  def loadJobConfig() : List[JobConfigEntity] = {
    // just load all currently scheduled jobs
    val jobConfigEntityList = _load("""SELECT 
    		def.job_definition_id job_definition_id
    		, plan.job_plan_id job_plan_id
    		, def.name report_name
    		, plan.run_time runtime
    		, plan.run_on_mon run_on_mon 
    		, plan.run_on_tue run_on_tue
    		, plan.run_on_wed run_on_wed
    		, plan.run_on_thu run_on_thu
    		, plan.run_on_fri run_on_fri
    		, plan.run_on_sat run_on_sat
    		, plan.run_on_sun run_on_sun
    		, plan.email_to email_to
    		, plan.email_cc email_cc
    		, plan.data_as_attachment data_as_attachment
    		, plan.filename filename
    		from zb_t_job_definition def
    			, zb_t_job_plan plan
    		where def.job_definition_id = plan.job_definition_id
    """, Nil)

	// now load all parameter
	val jobParamGlue = new JobParamGlue()
	val paramList = jobParamGlue.loadJobParam()
	
	//now fill the parameter list attribute of the JobConfigEntity with the correct parameter entity list
	jobConfigEntityList.foreach(e => e.paramList = paramList.filter(param => if (param.jobPlanId == e.jobPlanId) true else false))
    jobConfigEntityList
  }
  
    def deleteJob(entity: JobConfigEntity) : Boolean = {
		var isSuccess = false
		var deletedRows : Int = 0
		
		val con = RootApp.datasource.getConnection()
		val pstmtSchedule   = con.prepareStatement("""DELETE FROM zb_t_job_schedule WHERE job_plan_id = ? """)
		val pstmtParams   = con.prepareStatement("""DELETE FROM zb_t_job_plan_params WHERE job_plan_id = ? """)
		val pstmtJob   = con.prepareStatement("""DELETE FROM zb_t_job_plan WHERE job_plan_id = ? """)
		try {			
			/* To maintain the delete operation as a single transaction */ 
			con.setAutoCommit(false)
			
			pstmtSchedule.setInt (1, entity.jobPlanId) 		
			deletedRows = pstmtSchedule.executeUpdate()	

			pstmtParams.setInt (1, entity.jobPlanId) 		
			deletedRows = pstmtParams.executeUpdate()	

			pstmtJob.setInt (1, entity.jobPlanId) 		
			deletedRows = pstmtJob.executeUpdate()	
			
			/* Commit the total transaction */
			con.commit()
			isSuccess = true
		} catch {
			case sqlE:SQLException => { 
				isSuccess = false
				log.error("Deletion of Job with JOB_PLAN_ID "+ entity.jobPlanId +" failed! ",sqlE) 
				con.rollback()
				throw sqlE
			}
			case e: Throwable => {
				isSuccess = false
				log.error("Deletion of Job with JOB_PLAN_ID "+ entity.jobPlanId +" failed! ",e) 
				con.rollback()
				throw e
			}						
		} finally {
		  if(pstmtSchedule != null)pstmtSchedule.close()
		  if(pstmtParams != null)pstmtParams.close()
		  if(pstmtJob != null)pstmtJob.close()		  
		  if(con != null)con.close()
			log.debug("Delete on JOB_PLAN_ID in ZB_T_JOB_PLAN (and Child tables) : status:" + isSuccess)
		}//end of try
		
		isSuccess  	    				  
  }
    
  def getEmptyJobConfigEntity() : JobConfigEntity = {
    new JobConfigEntity(-1 // default for nothing as scala Int cannot be initialized with null later use options!
						, -1 // default for nothing as scala Int cannot be initialized with null later use options!
					    , ""
					    , ""
					    , false
					    , false
					    , false
					    , false
					    , false
					    , false
					    , false
					    , ""
					    , ""
					    , false
					    , "")
  }
  
  def createNewJobConfiguration (newEntity: JobConfigEntity) = {}
    
}