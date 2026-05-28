package net.metrosystems.base.web.session

@serializable 
case class SessionEntity (
    var _key: String = ""
  , var _value: Option[Any]) {
	
	def key = _key
	def key_=(s: String): Unit = {		
		_key = s
	}
	
	def value = { _value }
	def value_=(op: Option[Any]): Unit = {	
		_value = op
	}
}