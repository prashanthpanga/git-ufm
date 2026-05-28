package net.metrosystems.ufm.jobcontrol.entity
import java.util.Date
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType

@serializable
case class JobConfigEntity (var jobDefinitionId: Int
			, var jobPlanId: Int
            , var reportName: String
            , var _runtime: String
            , var _monday: Boolean
            , var _tuesday: Boolean
            , var _wednesday: Boolean
            , var _thursday: Boolean
            , var _friday: Boolean
            , var _saturday: Boolean
            , var _sunday: Boolean
            , var _emailTo: String
            , var _emailCC: String
            , var _dataAsAttachment: Boolean
            , var _filename: String 
			) extends Persistable[JobConfigEntity] with StateChange {

	val tablename = ""
  
	var _paramList : List[JobParamEntity] = Nil
  	def paramList = _paramList
	def paramList_=(l: List[JobParamEntity]): Unit = {		
		_paramList = l
	}

	
	
//  	def jobDefinitionId = _jobDefinitionId
//	def jobDefinitionId_=(i: Int): Unit = {		
//		_jobDefinitionId = i
//	}
//
//  	def jobPlanId = _jobPlanId
//	def jobPlanId_=(i: Int): Unit = {		
//		_jobPlanId = i
//	}
//
//  	def reportName = _reportName
//	def reportName_=(s: String): Unit = {		
//		_reportName = s
//	}

	def runtime = if (_runtime == null) "" else _runtime
	def runtime_=(s: String): Unit = {		
		if (s == null) _runtime = "" else _runtime = s
		setChangeType(StateChangeType.UPDATE)
	}

  	def monday = _monday
	def monday_=(b: Boolean): Unit = {		
		_monday = b
		setChangeType(StateChangeType.UPDATE)
	}

  	def tuesday = _tuesday
	def tuesday_=(b: Boolean): Unit = {		
		_tuesday = b
		setChangeType(StateChangeType.UPDATE)
	}

  	def wednesday = _wednesday
	def wednesday_=(b: Boolean): Unit = {		
		_wednesday = b
		setChangeType(StateChangeType.UPDATE)
	}

  	def thursday = _thursday
	def thursday_=(b: Boolean): Unit = {		
		_thursday = b
		setChangeType(StateChangeType.UPDATE)
	}

  	def friday = _friday
	def friday_=(b: Boolean): Unit = {		
		_friday = b
		setChangeType(StateChangeType.UPDATE)
	}

  	def saturday = _saturday
	def saturday_=(b: Boolean): Unit = {		
		_saturday = b
		setChangeType(StateChangeType.UPDATE)
	}

  	def sunday = _sunday
	def sunday_=(b: Boolean): Unit = {		
		_sunday = b
		setChangeType(StateChangeType.UPDATE)
	}
  	
   	def emailTo = if (_emailTo == null) "" else _emailTo 
	def emailTo_=(s: String): Unit = {		
		if (s == null) _emailTo = "" else _emailTo = s
		setChangeType(StateChangeType.UPDATE)
	}

  	def emailCC = if (_emailCC == null) "" else _emailCC
	def emailCC_=(s: String): Unit = {		
		if (s == null) _emailCC = "" else _emailCC = s
		setChangeType(StateChangeType.UPDATE)
	}

  	def dataAsAttachment = _dataAsAttachment
	def dataAsAttachment_=(b: Boolean): Unit = {		
		_dataAsAttachment = b
		setChangeType(StateChangeType.UPDATE)
	}
  	
 	def filename = if (_filename == null) "" else _filename
	def filename_=(s: String): Unit = {
		if (s == null) _filename = "" else _filename = s
		setChangeType(StateChangeType.UPDATE)
	}
  
  
  
}