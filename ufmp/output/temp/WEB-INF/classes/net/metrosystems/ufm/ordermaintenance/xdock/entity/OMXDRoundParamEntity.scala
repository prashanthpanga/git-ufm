package net.metrosystems.ufm.ordermaintenance.xdock.entity

import java.lang.{Boolean => JBoolean}

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.math.abs

import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable
case class OMXDRoundParamEntity (dist: Float, 
    dcMoq:   Float, dcOrdFactor:   Boolean, 
    suppMoq: Float, suppOrdFactor: Boolean) 