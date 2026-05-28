package net.metrosystems.ufm.changepassword.entity

@serializable
case class ChangePwdEntity (var userId:String){
  var oldPassWord:String =""
  var newPassWord:String = ""
  var repeatPassword:String = ""
  var isFromLogin = false
}


@serializable
case class UserResDataEntity ( var SL:String =  null,
							var puar: String = null,
							var SID : Int = 0,
							var strName : String = null){}