package net.metrosystems.ufm.stockassignment.entity

import java.sql.ResultSet
import java.util.Date
import java.sql.Connection
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.persistence.RawORM
import net.metrosystems.base.web.RootApp
import scala.runtime.RichFloat
import scala.collection.mutable.ListBuffer

@serializable
class StockAssignStockDetailsGlue extends DBGlue[StockAssignStockDetailsEntity]{
  
  /* Declared to get the SL Hier Lfd */
	val saArtDcStGlue = new StockAssignArtDcStGlue()
	
	def defaultMapping = (rs: ResultSet) => {
		
		var phyQty:Option[Float] = Option(rs.getFloat("PhyQty"))
		if(rs.wasNull()) { phyQty = None }
    
    var wa_menge:Option[Float] = Option(rs.getFloat("wa_menge"))
   // if (rs.wasNull()) ufmStock = None
		
		val entity =new StockAssignStockDetailsEntity(rs.getInt("artNr"),
			rs.getInt("varNr"),
			rs.getInt("gebiNr"),
			rs.getInt("dcNr"),
			//rs.getInt("vlHLfd"), //QC19351: removed NNBP fetching from stock details screen
			rs.getInt("vorbestArtId"),
			(Option(rs.getInt("TID")).getOrElse(0)),
			(Option(rs.getInt("OrderNo")).getOrElse(0)),
			(Option(rs.getDate("DeliveryDay")).getOrElse(new Date("11/11/1999"))),
			(Option(rs.getString("SuppName")).getOrElse("")),
			(Option(rs.getInt("SuppNo")).getOrElse(0)),
			(Option(rs.getFloat("OrdQty")).getOrElse(0)),
			(Option(rs.getFloat("UFMPrice")).getOrElse(0)),
			phyQty,
			0f,
			(Option(rs.getFloat("distQty")).getOrElse(0)),
			0f,
			//(Option(rs.getFloat("nnek_eur")).getOrElse(0)), //QC19351: removed NNBP fetching from stock details screen
			rs.getInt("ordArtId"),
			true)
    entity.giQty_=(wa_menge)
    entity
      
	}
	                                                                		

	def loadAll() = _load(queryForStockDetails, Nil)
	def load(id: Int) = _load("", List(id)).head
	
	def save() = {}
	def save(entitiy: StockAssignStockDetailsEntity) = {}
	def update(entity: StockAssignStockDetailsEntity) = {}
	
	/**
	 * To get the required stock details 
	 */
	def getStockDetails(liParam: List[Any], selFilterEnty: StockAssignSelectedEntity): List[StockAssignStockDetailsEntity] = {
		var result = new StringBuffer()
    result = if(selFilterEnty != null) getClause(selFilterEnty.puar) else result
    var liSaSdEnty = _load((queryForStockDetails + result), liParam)
		liSaSdEnty.foreach(enty => enty.evaluateCalcFields)
		liSaSdEnty
	}
	
	/**
	 * To get the sales line hierarchical number by giving the project id.
	 * as getSLHierLfd is defined in StockAssignArtDcStGlue, it will call this method.
	 */
	def getVLHierLfd(projectId: Int): Option[Int] = {
    var result: Option[Int] = None
		val con = RootApp.datasource.getConnection()
		try {	result = saArtDcStGlue.getVLHierLfd(projectId, con) } finally { if (con != null) con.close() }			
  	result
  } //end of doSync
		
 /*where condition*/
  def getClause(puar: Int): StringBuffer = {
  var queryString = new StringBuffer()
  RootApp.considerOnlyGRE(puar) match {
    case true => queryString.append("and zlb.artikel_status = 'GRE' order by zb.LIEFER_DAT, zb.BESTELL_NR")
    case false => queryString.append("and (zlb.artikel_status is null or NVL (zlb.artikel_status, 'NEW') IN ( 'EXP','GRE','WWS','QU_UPD','PR_UPD') )  order by zb.LIEFER_DAT, zb.BESTELL_NR")
  }
  queryString
}// getClause
  
  
/* Query to get the stock details of a DC */
val queryForStockDetails = """
SELECT
 zlb.art_nr  AS artNr ,
  zlb.var          AS varNr ,
  zlb.gebi_nr      AS gebiNr ,
  zb.lager_lief_nr AS dcNr
  --,zkd.hier_lfd as vlHLfd   //QC19351: removed NNBP fetching from stock details screen
  ,
  zlb.vorbest_art_xd_id vorbestArtId ,
  zb.tid            AS "TID" ,
  zb.BESTELL_NR     AS "OrderNo" ,
  zb.LIEFER_DAT     AS "DeliveryDay" ,
  ll.MATCH_NAME     AS "SuppName" ,
  zb.LIEF_NR        AS "SuppNo" ,
  zlb.BESTELL_MENGE AS "OrdQty" ,
  zlb.EK_PREIS_EUR  AS "UFMPrice" ,
  zlb.LIEFER_MENGE  AS "PhyQty"
  --,zbv.wa_menge        as "ufmStock"
  ,
  (SELECT SUM (wa_menge)
  FROM zb_bkz_verteilung
  WHERE tid_lief = zb.tid
  AND art_nr     = zlb.art_nr
  AND var        = zlb.var
  AND gebi_nr    = zlb.gebi_nr
  ) as "wa_menge"
    ,
  zlb.VERTEILTE_MENGE AS "distQty"
  ,
  zlb.VORBEST_ART_XD_ID ordArtId
FROM zb_bestellung zb ,
  zb_lief_bestellung zlb ,
  li_lieferant ll ,
  zb_projektartikel_xd zpax ,
  zb_projekt_art_vl_xd zpavx
WHERE zlb.projektartikel_xd_id = zpax.projektartikel_xd_id
AND zpax.projektartikel_xd_id  =zpavx.projektartikel_xd_id
AND zb.projekt_vl_xd_id        =zpavx.projekt_vl_xd_id
AND TRUNC(?) BETWEEN zpax.gueltig_ab AND zpax.gueltig_bis
AND TRUNC(?) BETWEEN zpavx.gueltig_ab AND zpavx.gueltig_bis
AND zpax.projekt_xd_id = ?
AND zpax.art_nr        = zlb.art_NR
AND zpax.var           = zlb.var
AND zpax.gebi_nr       = zlb.gebi_nr
AND zb.tid             = zlb.tid
  and zb.liefer_dat     <= trunc(?)
  and zb.lief_nr        =  ll.lief_nr
--QC19351: removed NNBP fetching from stock details screen
--  and zkd.art_nr        =  zlb.art_NR
--  and zkd.var           =  zlb.var
--  and zkd.hier_lfd      =  ?        -- VL Hier Lfd
--  and zkd.ek_gebi_nr    =  zlb.gebi_nr
--  and zkd.lief_nr       =  zb.lager_lief_nr
--  and zb.liefer_dat between zkd.gueltig_ab and zkd.gueltig_bis
  and zlb.art_NR        = ?
  and zlb.var           = ?
  and zlb.gebi_nr       = ?
  and zb.lager_lief_nr  = ?
  and zb.BESTELL_TYP    =  ?
  and zb.bestell_status =  ?
  --and (zlb.artikel_status is null or NVL (zlb.artikel_status, 'NEW') IN ( 'EXP','GRE','WWS') )  
  --order by zb.LIEFER_DAT, zb.BESTELL_NR   
"""      
	
/* Query to get the stock details of a DC, to introduce nnek_eur in the query this is changed 
	val queryForStockDetailsOld = """
 select 
 zb.tid 			as "TID"
,zb.BESTELL_NR      as "OrderNo"
,zb.LIEFER_DAT      as "DeliveryDay"
,ll.MATCH_NAME      as "SuppName"
,zb.LIEF_NR         as "SuppNo" 
,zlb.BESTELL_MENGE  as "OrdQty"
,zlb.EK_PREIS_EUR   as "UFMPrice"
,zlb.LIEFER_MENGE   as "PhyQty"
--,decode (zlb.LIEFER_MENGE , null, zlb.BESTELL_MENGE , 0, zlb.BESTELL_MENGE, null) as "OpenQty"
,zlb.VERTEILTE_MENGE as "distQty"
--,decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) as "RemQty"
from  zb_bestellung zb 
     ,zb_lief_bestellung  zlb 
     ,li_lieferant ll
where
  zb.PROJEKT_VL_XD_ID in (
		select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
		 where b.PROJEKT_XD_ID = ? 
		 and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
		 and b.status = 'IWO' ) 
  and zb.tid            =  zlb.tid
  and zb.BESTELL_TYP    =  'STOC'
  and zb.bestell_status = 'EXP'
  and zb.lief_nr        = ll.lief_nr 
  and zb.liefer_dat     <= trunc(sysdate + 1)  
  --and (zlb.artikel_status is not null and zlb.artikel_status <> 'CLO')
  and zlb.art_NR 		= ?
  and zlb.var 			= ?
  and zlb.gebi_nr 		= ?
  and zb.lager_lief_nr 	= ?
  order by zb.BESTELL_NR
"""*/
}//end of class.