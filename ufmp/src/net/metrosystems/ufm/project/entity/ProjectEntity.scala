package net.metrosystems.ufm.project.entity

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import scala.annotation.serializable
import java.util.Date

@serializable
case class ProjectEntity( var proName: String,
              var puar: Int,
              var validUntil: Date,
              var validFrom: Date,
              var status: String,
              var proId:Long,
              var proVl: Long,
              var holApproval: Boolean,
              var proType: Int, 
              var isSplitAllowed: Boolean,
              var isMDLSExpAllow4Puar:Boolean,
              var portTime1:String,
              var portTime2:String,
              var assorCOT1:String,
              var assorCOT2:String,
              var isAutoExpAllowed:Boolean,
              var isPushThroughAlllowed :Boolean,
              var isWSExport: Boolean,
              var _moqPercentage:Float,
              var AUTOEXP_PORT1_STATUS:Int=0,
              var AUTOEXP_PORT2_STATUS:Int=0 ) extends StateChange {
  var puarPortTime1:String=""
  var puarPortTime2:String=""
  var puarCOT1:String=""
  var puarCOT2:String=""
  var period = ""
  var projectType = ""
   var _sqsBoxesAllowed: Float = 0.0f
   var _sqsMultipleDMS: Float = 0.0f
   var _sqsMaxSB: Float = 0.0f
  var isActiveSl = true
  var isSelectedRow = false
  var oldValidUntil: Date = null
  def moqPercentage = _moqPercentage
  def sqsBoxesAllowed=_sqsBoxesAllowed
  def sqsMultipleDMS=_sqsMultipleDMS
  def sqsMaxSB=_sqsMaxSB
  def sqsBoxesAllowed_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _sqsBoxesAllowed = f
  }
  
  def sqsMultipleDMS_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _sqsMultipleDMS = f
  }

   def sqsMaxSB_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _sqsMaxSB = f
  }

  def moqPercentage_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _moqPercentage = f
  }
  
  
} //end of the ProjectEntity
