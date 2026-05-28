package net.metrosystems.ufm.orderschema.entity

import scala.annotation.serializable

import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.{StateChange, StateChangeType}

@serializable
case class OSArticleEntity (var art_no: Int
									, var art_bez: String
									, var sorten_text: String
									, var varnr: Int
									, var gebi_nr: Int
									, var selected: Boolean = false) 
    								extends Persistable[OSArticleEntity] with StateChange{
  
	val tablename = ""

	/** To set the required change type */
	override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state }//end of setChangeType
	
  var _osGrpVlId:Option[Int] = None
  def OsGrpVlId = _osGrpVlId
  def OsGrpVlId_=(i: Option[Int]): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _osGrpVlId = i
  }

  var _osArtVlId:Option[Int] = None
  def OsArtVlId = _osArtVlId
  def OsArtVlId_=(i: Option[Int]): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _osArtVlId = i
  }
  
  var _osArtId:Option[Int] = None
  def OsArtId = _osArtId
  def OsArtId_=(i: Option[Int]): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _osArtId = i
  }	  
    
}