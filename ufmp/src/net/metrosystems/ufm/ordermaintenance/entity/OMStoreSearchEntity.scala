package net.metrosystems.ufm.ordermaintenance.entity

import java.lang.{Boolean => JBoolean}

import scala.annotation.serializable

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType

/**
 * An entity which holds store information.
 */
@serializable
case class OMStoreSearchEntity (   var id : Int
								 , var name: String
								 , var isSelected:Boolean = false) 
    
  