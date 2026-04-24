package net.metrosystems.ufm.generalparameter.entity

import java.util.Date

import scala.annotation.serializable

@serializable 
case class OrderSchemaEntity (
    var id: Long     
  , var validFrom: Date  
  , var validTo: Date) {
}