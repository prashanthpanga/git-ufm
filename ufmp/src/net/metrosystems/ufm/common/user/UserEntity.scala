package net.metrosystems.ufm.common.user

@serializable 
case class UserEntity (
    var _id: String = ""
  , var _role: String
  , var _applID: String
  , var _funcID: Int) {
	
	def id = _id
	def id_=(s: String): Unit = _id = s
	
	def role = _role 
	def role_=(s: String): Unit = _role = s
		
	def applID = _applID 
	def applID_=(s: String): Unit = _applID = s
	
	def funcID = _funcID 
	def funcID_=(i: Int): Unit = _funcID = i
}//end of UserEntity