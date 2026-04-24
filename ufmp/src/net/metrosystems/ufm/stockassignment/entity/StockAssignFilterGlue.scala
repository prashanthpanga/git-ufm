package net.metrosystems.ufm.stockassignment.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet

@serializable
class StockAssignFilterGlue extends DBGlue[StockAssignFilterEntity] {
	def defaultMapping = (rs: ResultSet) => new StockAssignFilterEntity(rs.getDate("DELIVERY_DAY_STORE"), rs.getDate("DEL_DAY_DC"), rs.getInt("CUT_OFF"), rs.getDate("ORDER_DATE"), rs.getInt("PROJEKT_XD_ID"))
	
	def load(projektID: Int) = _load("SELECT distinct DELIVERY_DAY_STORE, DEL_DAY_DC,CUT_OFF, ORDER_DATE,PROJEKT_XD_ID from ZB_ASSORTMENT_FILTER_VIEW where ORDER_DATE = trunc(sysdate) and PROJEKT_XD_ID =?", List(projektID)).head
	def loadAll() = _load("SELECT * FROM ZB_ASSORTMENT_FILTER_VIEW", Nil)
	def loadAll_old(orderDay: String, projektID: Int) = _load("SELECT distinct DELIVERY_DAY_STORE, DEL_DAY_DC,CUT_OFF, ORDER_DATE,PROJEKT_XD_ID from ZB_ASSORTMENT_FILTER_VIEW where ORDER_DATE = to_date(?,'dd.mm.yyyy') and PROJEKT_XD_ID =? order by DEL_DAY_DC", List(orderDay, projektID))
	def loadAll(assortType: Int, orderDay: java.sql.Date, projektID: Int, cut_off_time: String = "1+2") = {
		/* var cutOffTime = 1
		if(cut_off_time != null && cut_off_time.trim().equalsIgnoreCase("1")) cutOffTime = 1
		else cutOffTime = 2 */
	 	_load(assortFilterQry, List(assortType, orderDay, orderDay, projektID))
	}
	
	def save() = {}
	def save(entitiy: StockAssignFilterEntity) = {}
	def update(entity: StockAssignFilterEntity) = {}
	
	val assortFilterQry = """
SELECT distinct DELIVERY_DAY_STORE, DEL_DAY_DC,CUT_OFF, ORDER_DATE,PROJEKT_XD_ID from ZB_ASSORTMENT_FILTER_VIEW 
    where assort_type = ?
          and trunc(?) between valid_from and valid_until
          and order_date = trunc(?)
          and PROJEKT_XD_ID = ?           
          --and (cut_off = 1 or cut_off = ?)
      order by DEL_DAY_DC
"""
}//end of class