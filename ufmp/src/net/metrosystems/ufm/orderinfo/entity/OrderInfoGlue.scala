package net.metrosystems.ufm.orderinfo.entity

import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import scala.collection.mutable.ListBuffer

class OrderInfoGlue(filterEntity:OrderInfoFilterEntity) extends DBGlue[OrderInfoEntity] {
log.debug("call OrderInfoGlue")
  def defaultMapping = (rs: ResultSet) => OrderInfoEntity(rs.getInt("art_nr"), 
      rs.getInt("var"),
      rs.getInt("gebi_nr"),
      rs.getInt("subsys_art_nr"),
      rs.getInt("lief_nr"),
      rs.getString("lager_lief_nr"),
      rs.getLong("bestell_nr"),
      rs.getDate("bestell_dat"),
      rs.getDate("liefer_dat"),
      rs.getFloat("akt_menge"),
      rs.getLong("markt_bestell_nr_1"),
      rs.getInt("hier_lfd"),
      rs.getString("buc"),
      rs.getString("sotype"),
      rs.getString("potype"),
      rs.getDate("dc_del_dat"),
      rs.getFloat("wa_menge"),
      rs.getDate("po_bestell_dat"),
      rs.getFloat("ordQty"))
  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: OrderInfoEntity) = {}
  def update(entity: OrderInfoEntity) = {}
  def loadAll = _load("", Nil)

 def getOrdersList1: ListBuffer[OrderInfoEntity] = {
    
     var result = ListBuffer[OrderInfoEntity]()
    val con = RootApp.datasource.getConnection()
    try {
      val queryWithWhereClause = QueryforNonDsd + whereClauseForMain().toString()+whereClauseForsupplier().toString()+QueryforNonDsd1+QueryforNonDsd2+ whereClauseForMain1().toString()+whereClauseForsubsys_art_nr().toString()
       log.debug("Non DSD orders query:::::::::::::::"+queryWithWhereClause)
    
      val pstmt =con.prepareStatement(queryWithWhereClause)
      val rs:ResultSet = pstmt.executeQuery()
      while (rs.next()) {
        result.append(new OrderInfoEntity(rs.getInt("art_nr"),
          rs.getInt("var"),
          rs.getInt("gebi_nr"),
          rs.getInt("subsys_art_nr"),
          rs.getInt("lief_nr"),
          rs.getString("lager_lief_nr"),
          rs.getLong("bestell_nr"),
          rs.getDate("bestell_dat"),
          rs.getDate("liefer_dat"),
          rs.getFloat("akt_menge"),
          rs.getLong("markt_bestell_nr_1"),
          rs.getLong("hier_lfd"),
          rs.getString("buc"),
          rs.getString("sotype"),
          rs.getString("potype"),
          rs.getDate("dc_del_dat"),
          rs.getFloat("wa_menge"),
          rs.getDate("po_bestell_dat"),
		  rs.getFloat("ordQty")))
      } // end of while loop
      if (rs != null){
        rs.close()
      } 
    } catch {
      case sqlE:SQLException => { 
        log.error("insertHeaderTabRecord()Insert operation is failed: for article: Query:"  ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertHeaderTabRecord()Insert operation is failed: for article: Query:"  ,e)
       throw e
      }           
    } finally {
        /* do finally operations */      
          if (con != null) con.close()
    }//end of try
     result 
   }

    def getDsdOrdersList: List[OrderInfoEntity] = {
     val queryWithWhereClause = QueryforDsd+whereClauseForMain().toString()+whereClauseFordsdsupplier().toString()+QueryforDsd1
       log.debug("DSD orders query::::::::::::::"+queryWithWhereClause)
      var flatLb = _load(queryWithWhereClause,List())
      flatLb
   }
val QueryforNonDsd = """SELECT art_list.art_nr art_nr,art_list.var var,art_list.gebi_nr gebi_nr,art_list.subsys_art_nr subsys_art_nr,art_list.lief_nr lief_nr,
  art_list.lager_lief_nr lager_lief_nr,art_list.bestell_nr bestell_nr,art_list.markt_bestell_nr_1 markt_bestell_nr_1,art_list.bestell_dat bestell_dat,
  art_list.liefer_dat liefer_dat,art_list.hier_lfd hier_lfd,
art_list.menge akt_menge,art_list.sotype sotype,art_list.potype potype,ma.gebi buc
,CASE WHEN art_list.potype = 'STOC' THEN order_del_dat ELSE zb020k01.get_dc_del_date(art_list.lager_lief_nr,art_list.bestell_dat,art_list.liefer_dat) END dc_del_dat
,art_list.wa_menge wa_menge
,art_list.po_bestell_dat po_bestell_dat
,art_list.ordQty ordQty
from
(SELECT sa.art_nr art_nr, sa.var var, sa.gebi_nr gebi_nr,
sa.wa_menge wa_menge,
     sa.subsys_art_nr subsys_art_nr, o.lief_nr lief_nr, s.lager_lief_nr lager_lief_nr, o.bestell_nr bestell_nr,o.liefer_dat order_del_dat,
     sa.markt_bestell_nr_1 markt_bestell_nr_1,
         s.bestell_dat bestell_dat, s.liefer_dat liefer_dat,
         o.bestell_dat po_bestell_dat,
        -- o.bestell_dat bestell_dat, o.liefer_dat liefer_dat,
        s.hier_lfd hier_lfd,NVL (akt_menge_1 + akt_menge_2 + akt_menge_3 + akt_menge_4, 0) menge,s.bestell_typ sotype,o.bestell_typ potype
		,t.bestell_menge ordQty
  FROM zb_bestellung s, zb_bkz_verteilung sa, zb_bestellung o, zb_lief_bestellung t
WHERE s.tid = sa.tid 
   and o.tid = sa.tid_lief
   and o.tid = t.tid
   and sa.projektartikel_xd_id = t.projektartikel_xd_id  --//UFM-787
   and NVL (akt_menge_1 + akt_menge_2 + akt_menge_3 + akt_menge_4, 0) > 0
   and nvl(o.bestell_typ,'NEW') != 'DSD'
   AND sa.status_export_mdls='EXP'
  -- and sa.status_export_store='EXP'
"""
val QueryforNonDsd1 = """) art_list,
 ma_gebinde ma
where ma.art_nr(+)=art_list.art_nr
and ma.gebi_nr(+)=art_list.gebi_nr
"""

val QueryforNonDsd2 = """union
  select distinct l.art_nr, l.var, l.gebi_nr, L.SUBSYS_ART_NR, b.lief_nr, b.lager_lief_nr, b.bestell_nr, null market_bestell_nr_1,b.bestell_dat, b.liefer_dat, b.hier_lfd, 0 akt_menge,
      null sotype, b.bestell_typ potype, ma.gebi buc,
      CASE WHEN b.bestell_typ = 'STOC' THEN b.liefer_dat ELSE zb020k01.get_dc_del_date(b.lager_lief_nr,b.bestell_dat,b.liefer_dat) END
      dc_del_dat
      ,null wa_menge
      ,b.bestell_dat
	  ,l.bestell_menge ordQty
  from zb_bestellung b, zb_lief_bestellung l, ma_gebinde ma
  where b.tid = l.tid
  and b.bestell_typ ='STOC'    
  and b.bestell_status != 'NEW'
  and ma.art_nr(+)=l.art_nr
  and ma.gebi_nr(+)=l.gebi_nr
  and not exists (select 1 from zb_bkz_verteilung v
   where l.tid = v.tid_lief
   and v.status_export_mdls IN ('EXP')) --//UFM-882
  """

val QueryforDsd = """SELECT art_dsd.art_nr art_nr,art_dsd.var var,art_dsd.gebi_nr gebi_nr,art_dsd.subsys_art_nr subsys_art_nr,art_dsd.lief_nr lief_nr,
  art_dsd.lager_lief_nr lager_lief_nr,art_dsd.bestell_nr bestell_nr,art_dsd.markt_bestell_nr_1 markt_bestell_nr_1,
  art_dsd.bestell_dat bestell_dat,art_dsd.liefer_dat liefer_dat,art_dsd.hier_lfd hier_lfd,
art_dsd.soll_menge akt_menge,art_dsd.sotype sotype,art_dsd.potype potype,ma.gebi buc,art_dsd.liefer_dat dc_del_dat
,art_dsd.wa_menge wa_menge,
art_dsd.bestell_dat po_bestell_dat,
art_dsd.ordQty ordQty
from 
(
select 
sa.art_nr art_nr, sa.var var, sa.gebi_nr gebi_nr,
(SELECT wa_menge
  FROM zb_bkz_verteilung
  WHERE tid_lief = s.tid
  AND art_nr     = sa.art_nr
  AND var        = sa.var
  AND gebi_nr    = sa.gebi_nr
  ) wa_menge,
     sa.subsys_art_nr subsys_art_nr, s.lief_nr lief_nr, s.lager_lief_nr lager_lief_nr, s.bestell_nr bestell_nr, 
     sa.bestell_nr markt_bestell_nr_1,
         s.bestell_dat bestell_dat, s.liefer_dat liefer_dat,
        s.hier_lfd hier_lfd,
        soll_menge soll_menge,
        s.bestell_typ sotype,s.bestell_typ potype,sa.bestell_menge ordQty
  FROM zb_bestellung s, zb_lief_bestellung sa
 where 1 = 1 
   and s.tid = sa.tid
   and s.bestell_typ ='DSD'
    and s.bestell_status='EXP'
   and  NVL (soll_menge, 0) > 0
"""
val QueryforDsd1 = """) art_dsd,
ma_gebinde ma
where ma.art_nr(+)=art_dsd.art_nr
and ma.gebi_nr(+)=art_dsd.gebi_nr"""
def whereClauseForsupplier()={
    val resultQuery = new StringBuffer()
val wordsArray = filterEntity.supplier.trim().split("[ ,;]+").mkString(",")
  if(wordsArray.size > 0) resultQuery.append(" AND o.lief_nr in (" + wordsArray + ") \n ")
  val dcArray = filterEntity.dc.trim().split("[ ,;]+").mkString(",")
  if(dcArray.size > 0) resultQuery.append(" AND o.lager_lief_nr in (" + dcArray + ") \n ")
  resultQuery
}
def whereClauseFordsdsupplier()={
    val resultQuery = new StringBuffer()
val wordsArray = filterEntity.supplier.trim().split("[ ,;]+").mkString(",")
  if(wordsArray.size > 0) resultQuery.append(" AND s.lief_nr in (" + wordsArray + ") \n ")
  
  resultQuery
}
   def whereClauseForMain()={
    val resultQuery = new StringBuffer()
   val wordsArray1 = filterEntity.artNr.trim().split("[ ,;]+").mkString(",")
  if(wordsArray1.size > 0) resultQuery.append(" AND sa.art_nr in (" + wordsArray1 + ") \n")

  val wordsArray2 = filterEntity.subArtNr.trim().split("[ ,;]+").mkString(",")
  if(wordsArray2.size > 0) resultQuery.append(" AND sa.subsys_art_nr in (" + wordsArray2 + ") \n")
  
  /* val wordsArray3 = filterEntity.selhId.trim().split("[ ,;]+").mkString(",")
  if(wordsArray3.size > 0) resultQuery.append(" AND s.hier_lfd in (" + wordsArray3 + ") \n")*/

  if(filterEntity.orderDayFrom != null && filterEntity.orderDayUntil != null)
    resultQuery.append("AND s.bestell_dat between  \'" + DateUtil.getQueryDate(filterEntity.orderDayUntil) + "\'" + " AND \'" + DateUtil.getQueryDate(filterEntity.orderDayFrom) + "\' \n")
    else if(filterEntity.orderDayFrom != null) resultQuery.append(" AND s.bestell_dat =  \'" + DateUtil.getQueryDate(filterEntity.orderDayFrom) + "\' \n" )
    
  if(filterEntity.delDayFrom != null && filterEntity.DelDayUntil != null)
    resultQuery.append("AND s.liefer_dat between  \'" + DateUtil.getQueryDate(filterEntity.delDayFrom) + "\'" + " AND \'" + DateUtil.getQueryDate(filterEntity.DelDayUntil) + "\' \n")
    else if(filterEntity.delDayFrom != null) resultQuery.append(" AND s.liefer_dat =  \'" + DateUtil.getQueryDate(filterEntity.delDayFrom) + "\' \n" )
  resultQuery
  }
   
  def whereClauseForMain1()={
    val resultQuery = new StringBuffer()
   
  val wordsArray2 = filterEntity.supplier.trim().split("[ ,;]+").mkString(",")
  if(wordsArray2.size > 0) resultQuery.append(" AND b.lief_nr in (" + wordsArray2 + ") \n ")  
  
  val dcArray = filterEntity.dc.trim().split("[ ,;]+").mkString(",")
  if(dcArray.size > 0) resultQuery.append(" AND b.lager_lief_nr in (" + dcArray + ") \n ")
   
  if(filterEntity.orderDayFrom != null && filterEntity.orderDayUntil != null)
    resultQuery.append("AND b.bestell_dat between  \'" + DateUtil.getQueryDate(filterEntity.orderDayUntil) + "\'" + " AND \'" + DateUtil.getQueryDate(filterEntity.orderDayFrom) + "\' \n")
    else if(filterEntity.orderDayFrom != null) resultQuery.append(" AND b.bestell_dat =  \'" + DateUtil.getQueryDate(filterEntity.orderDayFrom) + "\' \n" )
    
  if(filterEntity.delDayFrom != null && filterEntity.DelDayUntil != null)
    resultQuery.append("AND b.liefer_dat between  \'" + DateUtil.getQueryDate(filterEntity.delDayFrom) + "\'" + " AND \'" + DateUtil.getQueryDate(filterEntity.DelDayUntil) + "\' \n")
    else if(filterEntity.delDayFrom != null) resultQuery.append(" AND b.liefer_dat =  \'" + DateUtil.getQueryDate(filterEntity.delDayFrom) + "\' \n" )
  resultQuery
  }
  
  def whereClauseForsubsys_art_nr()={
    val resultQuery = new StringBuffer()
    
   val wordsArray1 = filterEntity.artNr.trim().split("[ ,;]+").mkString(",")
  if(wordsArray1.size > 0) resultQuery.append(" AND l.art_nr in (" + wordsArray1 + ") \n")
    
  val wordsArray = filterEntity.subArtNr.trim().split("[ ,;]+").mkString(",")
  if(wordsArray.size > 0) resultQuery.append(" AND l.subsys_art_nr in (" + wordsArray + ") \n")
  resultQuery
}
 
}