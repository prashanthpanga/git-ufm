package net.metrosystems.ufm.stockassignment.entity

import net.metrosystems.base.persistence.Persistable

@serializable
case class StockAssignStoreDetailsEntity (
		    var _comment: String) extends Persistable[StockAssignStoreDetailsEntity] {
	val tablename =""
	
  def comment = _comment
  def comment_=(str: String): Unit = {
		_comment = str
	}			  
}



