package net.metrosystems.base.web.ufmlogin.entity

import net.metrosystems.base.util.StateChange
import scala.collection.mutable.HashMap
/**
 * Entity for the login screen
 */
@serializable
case class LogonEntity(var logonName:String,
					   var logonPwd:String) extends StateChange{
	var logonPwdNew = ""
	var logonPwdRepeat = ""
	var pwdHasToChange = false
	var isUserLocked = false
	val roleMapping = HashMap[String,String]()
}