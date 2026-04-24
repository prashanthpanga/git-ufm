package net.metrosystems.ufm.storequantities.entity

import java.util.Date
import net.metrosystems.base.persistence.Persistable

@serializable
case  class FilterDetailsEntity (
      var _sl: Int //will be used to get VL_ID 
	, var _store: Option[Any] //bkz
	, var _cutOffTime1: String
	, var _cutOffTime2: Option[Any]
	    ) extends Persistable[StoreQtyArticleEntity] {
  
  
  
  def sl = _sl
	def sl_=(i: Int): Unit = {
		_sl = i
	}
  
  def store = { _store }
	def store_=(i: Option[Any]): Unit = {	
		_store = i
	}

	def cutOffTime1 = _cutOffTime1 
	def cutOffTime1_=(s: String): Unit = {
		if(s == null) _cutOffTime1 = ""
		else _cutOffTime1 = s
	}

	def cutOffTime2 = _cutOffTime2
	def cutOffTime2_=(s: Option[Any]): Unit = {
		_cutOffTime2 = s
	}
  
  
  val tablename = ""
}
	