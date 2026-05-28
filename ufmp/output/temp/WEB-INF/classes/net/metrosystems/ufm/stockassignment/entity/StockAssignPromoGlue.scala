package net.metrosystems.ufm.stockassignment.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet
import java.sql.Date

@serializable
class StockAssignPromoGlue extends DBGlue[StockAssignPromoEntity]{
	def defaultMapping = (rs: ResultSet) => new StockAssignPromoEntity(rs.getInt("WERB_ID"))
  
	def loadAll() = _load("", Nil)
	
	def loadAll(artNo: Int, variant: Int, bdlNo: Int, delDay: Date) = {
//	 ge  _load(promoIdInfoQry, List(artNo, variant, bdlNo, delDay, delDay))
	  _load(promoIdInfoQry, List(artNo, variant, bdlNo, delDay, delDay))
	}
	
	def load(art_nr: Int) = _load("", List(art_nr)).head
	
	def save() = {}
	def save(entitiy: StockAssignPromoEntity) = {}
	  
	val promoIdInfoQry = """
	  SELECT Distinct werb.werb_id
	  FROM    nb_werb_artikel werb
      WHERE   werb.art_nr = ?
		  AND werb.var = ?
		  AND werb.gebi_nr = ?
		  AND (EXISTS (SELECT werb_id
		                 FROM nb_werbungen werb_zeitr,
		                      nb_werb_zeitraeume zeitr
		               WHERE  werb_zeitr.werb_id = werb.werb_id
		                    AND werb_zeitr.zeitr_id = zeitr.zeitr_id
		                    AND trunc(?) BETWEEN zeitr.zeitr_von AND zeitr.zeitr_bis)
		        OR
		        EXISTS  (SELECT werb_id
		                 FROM nb_werbungen werb_zeitr,
		                      nb_werb_zeitraeume zeitr
		                 WHERE  werb_zeitr.werb_id = werb.werb_id
		                    AND werb_zeitr.zeitr_id = zeitr.zeitr_id
		                    AND trunc(? + 1) BETWEEN zeitr.zeitr_von AND zeitr.zeitr_bis))
	 """
}