package net.metrosystems.base.web.ufmlogin.entity

import net.metrosystems.base.util.StateChange
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap

/**
 * entity acting as base for UFMUserEntity
 */
@serializable
class UserEntity extends StateChange{
	var userId = ""
    var userRealname = ""
    var roles = ListBuffer[String]()
    var attribs = HashMap[String, Object]()
    var pwdAge = 0
    var logonRslt = ""
    
    def addRole(role:String):Unit = roles.+=(role)
    def hasRole(role:String):Boolean = roles.contains(role)
    def getRoles():ListBuffer[String] = this.roles
    def addAttribute(name:String,value:Object):Unit = attribs.put(name, value)
    def hasAttribute(name:String) = attribs.contains(name)
    def getAttribute(name:String):Object = attribs.get(name)
}