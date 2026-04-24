package net.metrosystems.ufm.stockassignment.entity

import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.UFMLogger._
import java.util.Date

class StockAssignExportEntity(var _projId: Int
							 ,var _expTyp: Int
							 ,var _ordDate: Date
							 ,var _delDate: Date
							 ,var _vlHierLfd: Int
							 ,var  _status: Int
							 ,var _eksg: Int
							 ,var _suplNo: Int
							 ,var _dcNo: Int
    						 ) extends Persistable[StockAssignExportEntity] {
	val tablename=""
	
	def projId = _projId
	def projId_=(i: Int): Unit = {		
		_projId = i
	}

	def expTyp = _expTyp
	def expTyp_=(i: Int): Unit = {		
		_expTyp = i
	}

	def ordDate = _ordDate
	def ordDate_=(d: Date): Unit = {		
		_ordDate = d
	}		

	def delDate = _delDate
	def delDate_=(d: Date): Unit = {		
		_delDate = d
	}
	
	def vlHierLfd = _vlHierLfd
	def vlHierLfd_=(i: Int): Unit = {		
		_vlHierLfd = i
	}
	
	def status = _status
	def status_=(i: Int): Unit = {		
		_status = i
	}
	
	def eksg = _eksg
	def eksg_=(i: Int): Unit = {		
		_eksg = i
	}	
	
	def suplNo = _suplNo
	def suplNo_=(i: Int): Unit = {		
		_suplNo = i
	}		
	
	def dcNo = _dcNo
	def dcNo_=(i: Int): Unit = {		
		_dcNo = i
	}		
}//end of class

