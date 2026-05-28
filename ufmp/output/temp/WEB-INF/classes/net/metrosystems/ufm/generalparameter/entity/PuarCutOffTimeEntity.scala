package net.metrosystems.ufm.generalparameter.entity

import java.lang.{Boolean => JBoolean}

import scala.annotation.serializable

import net.metrosystems.base.util.{StateChange, StateChangeType}

@serializable
case class PuarCutOffTimeEntity(
	  var _id: Option[Int] = None , var _sl: Int //will be used to get VL_ID 
	, var _store: Option[Any] //bkz
	, var _cutOffTime1: String
	, var _cutOffTime2: Option[String]
	, var _selfServiceStartTime: Option[Any]
	, var _selfServiceEndTime: Option[Any]
	, var _selfServiceEnabledStore : JBoolean = false
  ,var _stockdeallocationForCOT1: Option[Any]
  , var _stockdeallocationForCOT2PRED: Option[Any]
    ,var _port1:Option[Any]
    ,var _port2:Option[Any]
	, var canDelete: JBoolean = true) extends StateChange {

	def id = { if (_id != null) _id.get else _id }
	def id_=(i: Option[Int]): Unit = { _id = i }

	def sl = _sl
	def sl_=(i: Int): Unit = {
		setChangeType(StateChangeType.UPDATE)
		_sl = i
	}

	def store = { _store }
	def store_=(i: Option[Any]): Unit = {	
		setChangeType(StateChangeType.UPDATE)
		_store = i
	}

	def cutOffTime1 = _cutOffTime1 
	def cutOffTime1_=(s: String): Unit = {
		setChangeType(StateChangeType.UPDATE)
		if(s == null) _cutOffTime1 = ""
		else _cutOffTime1 = s
	}

	def cutOffTime2 = _cutOffTime2
	def cutOffTime2_=(s: Option[String]): Unit = {
		setChangeType(StateChangeType.UPDATE)
		_cutOffTime2 = s
	}
	
	/* Will be used to bind with initial store data */
	private var _tempStore:Int = -1
	def tempStore = _tempStore
	def tempStore_=(i: Int): Unit = {
		_tempStore = i
	} 
	
	def selfServiceStartTime=_selfServiceStartTime
	def selfServiceStartTime_=(s: Option[Any]): Unit = {
		setChangeType(StateChangeType.UPDATE)
		_selfServiceStartTime = s
	}
	
	def selfServiceEndTime=_selfServiceEndTime
	def selfServiceEndTime_=(s: Option[Any]): Unit = {
		setChangeType(StateChangeType.UPDATE)
		_selfServiceEndTime = s
	} 
	
	def selfServiceEnabledStore =  _selfServiceEnabledStore
	def selfServiceEnabledStore_=(b: JBoolean): Unit = {	
		setChangeType(StateChangeType.UPDATE)
		_selfServiceEnabledStore = b
	}
  def stockdeallocationForCOT1=_stockdeallocationForCOT1
  def stockdeallocationForCOT1_=(s: Option[Any]): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _stockdeallocationForCOT1 = s
}
  
  def stockdeallocationForCOT2PRED=_stockdeallocationForCOT2PRED
  def stockdeallocationForCOT2PRED_=(s: Option[Any]): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _stockdeallocationForCOT2PRED = s
  }
  def port1=_port1
  def port1_=(s: Option[Any]): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _port1 = s
  }
  
  def port2=_port2
  def port2_=(s: Option[Any]): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _port2 = s
  }
}
