package net.metrosystems.ufm.jobcontrol.entity

import java.lang.{Boolean => JBoolean}
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.persistence.Persistable
import java.util.Date

@serializable
case class JobStatusEntity (var _jobDefinitionId: Int
			, var _jobPlanId: Int
			, var _jobScheduleId: Int
            , var _reportName: String
            , var _runtime: String
            , var _monday: Boolean
            , var _tuesday: Boolean
            , var _wednesday: Boolean
            , var _thursday: Boolean
            , var _friday: Boolean
            , var _saturday: Boolean
            , var _sunday: Boolean
            , var _nextRun: Date
            , var _lastRun: Date
            , var _failures: Int
            , var _failureText: String
			) extends Persistable[JobStatusEntity] with StateChange {
			
	val tablename = ""

  	def jobDefinitionId = _jobDefinitionId
	def jobDefinitionId_=(i: Int): Unit = {		
		_jobDefinitionId = i
	}

  	def jobPlanId = _jobPlanId
	def jobPlanId_=(i: Int): Unit = {		
		_jobPlanId = i
	}

  	def jobScheduleId = _jobScheduleId
	def jobScheduleId_=(i: Int): Unit = {		
		_jobScheduleId = i
	}

  	def reportName = _reportName
	def reportName_=(s: String): Unit = {		
		_reportName = s
	}

	def runtime = _runtime
	def runtime_=(s: String): Unit = {		
		_runtime = s
	}

  	def monday = _monday
	def monday_=(b: Boolean): Unit = {		
		_monday = b
	}

  	def tuesday = _tuesday
	def tuesday_=(b: Boolean): Unit = {		
		_tuesday = b
	}

  	def wednesday = _wednesday
	def wednesday_=(b: Boolean): Unit = {		
		_wednesday = b
	}

  	def thursday = _thursday
	def thursday_=(b: Boolean): Unit = {		
		_thursday = b
	}

  	def friday = _friday
	def friday_=(b: Boolean): Unit = {		
		_friday = b
	}

  	def saturday = _saturday
	def saturday_=(b: Boolean): Unit = {		
		_saturday = b
	}

  	def sunday = _sunday
	def sunday_=(b: Boolean): Unit = {		
		_sunday = b
	}
  	
   	def nextRun = _nextRun
	def nextRun_=(d: Date): Unit = {		
		_nextRun = d
	}

  	def lastRun = _lastRun
	def lastRun_=(d: Date): Unit = {		
		_lastRun = d
	}

  	def failures = _failures
	def failures_=(i: Int): Unit = {		
		_failures = i
	}
  	
 	def failureText = if (_failureText == null ) "" else _failureText 
	def failureText_=(s: String): Unit = {		
		if (s == null) _failureText = "" else _failureText = s
	}
  	

	
}