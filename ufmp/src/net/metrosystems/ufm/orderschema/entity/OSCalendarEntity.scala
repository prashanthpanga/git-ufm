package net.metrosystems.ufm.orderschema.entity

import java.util.Date

import scala.annotation.serializable

import net.metrosystems.base.persistence.Persistable

@serializable
case class OSCalendarEntity(var validFrom: Date, 
    var odMon: String = "25.10", var odTue: String = "25.10", var odWed: String = "25.10", var odThu: String = "25.10", var odFri: String = "25.10", var odSat: String = "25.10", var odSun: String = "25.10", 
    var fdMon: String = "25.10", var fdTue: String = "25.10", var fdWed: String = "25.10", var fdThu: String = "25.10", var fdFri: String = "25.10", var fdSat: String = "25.10", var fdSun: String = "25.10",
    var sdMon: String = "25.10", var sdTue: String = "25.10", var sdWed: String = "25.10", var sdThu: String = "25.10", var sdFri: String = "25.10", var sdSat: String = "25.10", var sdSun: String = "25.10")
  extends Persistable[OSCalendarEntity] {
  val tablename = ""
}



