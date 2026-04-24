package net.metrosystems.base.web.login

import java.util.Date

case class User(var name: String, var pwd: String, var email: String, role: Int) {
  var funcId = 0
  var userId = ""
  var creationDate: Date = null
  var expiryDate: Date = null
  var lockDate: Date = null
  var accStatus = ""
  var shortUserId = ""

}