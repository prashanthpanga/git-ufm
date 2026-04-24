package net.metrosystems.ufm.jobcontrol.entity
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.persistence.Persistable
import java.util.Date
import net.metrosystems.base.util.StateChangeType
import java.text.SimpleDateFormat
import net.metrosystems.base.util.DateUtil

@serializable
case class JobParamEntity (var jobPlanId : Int
						, var jobParamId : Int
						, var _paramName : String
						, var _paramType : String
						, var _paramValueN : Int
						, var _paramValueC : String = "0"
						, var _paramValueD : Date
						, var _paramValue : String
						) extends Persistable[JobConfigEntity] with StateChange {

  	val tablename = ""
  	  
	def paramName = if (_paramName == null) "" else _paramName
	def paramName_=(s: String): Unit = {		
		if (s == null) _paramName = "" else _paramName = s
		setChangeType(StateChangeType.UPDATE)
	}

	def paramType = if (_paramType == null) "" else _paramType
	def paramType_=(s: String): Unit = {		
		if (s == null) _paramType = "" else _paramType = s
		setChangeType(StateChangeType.UPDATE)
	}

	def paramValueN = _paramValueN
	def paramValueN_=(i: Int): Unit = {		
		_paramValueN = i
		setChangeType(StateChangeType.UPDATE)
	}

	def paramValueC = if (_paramValueC == null) "0" else _paramValueC
	def paramValueC_=(s: String): Unit = {		
		if (s == null) _paramValueC = "0" else _paramValueC = s
		setChangeType(StateChangeType.UPDATE)
	}

  	def paramValueD = if (_paramValueD == null) DateUtil.getDate("01.01.1900") else _paramValueD
	def paramValueD_=(d: Date): Unit = {		
		_paramValueD = d
		setChangeType(StateChangeType.UPDATE)
	}

  	// this is a general attribute for a parameter value. 
  	// if one calls its setter, it will fill either paramValueN, paramValueC or paramValueD depending on the type and thus overwrites any values in these attributes!
  	// so best use this attribute to set the values of the other ones (after setting the correct type!).
  	// same is for the getter. It will get the value of the given type from the other attributes and convert it to a string
  	// The other ones are available for purposes if one wants to show all 3 fields and maybe wants to build a table which allows direct settings of all columns. 
//	def paramValue = if (_paramValue == null) "" else _paramValue

  	def paramValue = _paramType match {
  	  case "N" => _paramValueN.toString()
  	  case "C" => paramValueC
      case "D" => paramValueD.toString()
      case _ => "#INVALID VALUE"
  	}
	def paramValue_=(s: String): Unit = {		
		if (s == null) {
		  _paramValue = "" 
		  _paramType match {
		    case "N" => _paramValueN = 0
		    case "C" => _paramValueC = "0"
		    case "D" => _paramValueD = null
		  }
		} else {
		  _paramValue = s
		  _paramType match {
		    case "N" => _paramValueN = _paramValue.toInt
		    case "C" => _paramValueC = _paramValue
		    case "D" => {val dateFormat = new SimpleDateFormat("dd.MM.yyyy")
		    			val date = dateFormat.parse(_paramValue)
		    			_paramValueD = date} 
		  }
		}
		setChangeType(StateChangeType.UPDATE)
	}

	
	
}