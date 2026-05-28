package net.metrosystems.ufm.preorderingDistribution.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.PreparedStatement
import java.sql.ResultSet
import scala.collection.mutable.ListBuffer
import java.sql.SQLException
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil

@serializable
class PreOrderReportDataGlue() extends DBGlue [PreOrderReportDataEntity] {
  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: PreOrderReportDataEntity) = {}
  def update(entity: PreOrderReportDataEntity) = {}
  def loadAll = _load("", Nil)
  def defaultMapping = (rs: ResultSet) => null
  
  var lbPFArtList = ListBuffer[PreOrderArticleInfo]()
  
  def getarticlesList(preOrdId: Int): ListBuffer[PreOrderReportDataEntity] = {
  var result = ListBuffer[PreOrderReportDataEntity]()
    val con = RootApp.datasource.getConnection()
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    try {
    
      pstmt = con.prepareStatement(QueryforPreOrderReportData)
      pstmt.setInt(1, preOrdId)

      rs= pstmt.executeQuery()
      while (rs.next()) {
        val st_cap_from = if (rs.getDate("st_cap_from") != null) DateUtil.toUtilDate(rs.getDate("st_cap_from")) else null
        val st_cap_to = if (rs.getDate("st_cap_to") != null) DateUtil.toUtilDate(rs.getDate("st_cap_to")) else null
        val st_sale_from = if (rs.getDate("st_sale_from") != null) DateUtil.toUtilDate(rs.getDate("st_sale_from")) else null
        val st_sale_to = if (rs.getDate("st_sale_to") != null) DateUtil.toUtilDate(rs.getDate("st_sale_to")) else null
        val dc_del_day = if (rs.getDate("dc_del_day") != null) DateUtil.toUtilDate(rs.getDate("dc_del_day")) else null
        val st_del_day = if (rs.getDate("st_del_day") != null) DateUtil.toUtilDate(rs.getDate("st_del_day")) else null
        result.append(new PreOrderReportDataEntity(rs.getInt("id_no"),
          rs.getString("id_description"),
          st_cap_from,
          st_cap_to,
          st_sale_from,
          st_sale_to,
          rs.getString("projekt_name"),
          rs.getString("flowtype"),
          rs.getInt("art_nr"),
          rs.getInt("var_nr"),
          rs.getInt("sbn"),
          rs.getInt("bbn"),
          rs.getString("art_description"),
          dc_del_day,
          st_del_day,
          rs.getInt("sid"),
          rs.getString("store_desc"),
          rs.getInt("dc"),
          rs.getString("supp"),
          rs.getFloat("qty"),
          rs.getString("pt")))
      } // end of while loop
      if (rs != null) {
        rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getarticlesList() failed: due to sql exception" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("failed to run getarticlesList()" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  }
  
val QueryforPreOrderReportData= """SELECT DISTINCT id_no, id_description, st_cap_from, st_cap_to, st_sale_from,
       st_sale_to, projekt_name, flowtype, art_nr, var_nr, sbn, bbn,
       art_description, dc_del_day, st_del_day, SID, store_desc, dc,
       NVL (podata.lief_nr, suppnr) supp, qty, pt
  FROM (SELECT *
          FROM (SELECT DISTINCT lief.art_nr AS artnr, lief.var AS varnr,
                                lief.gebi_nr AS gebinr, li.lief_nr AS suppnr,
                               RANK () OVER (PARTITION BY  lief .art_nr,lief.var, lief.gebi_nr ORDER BY li.lief_nr) rn,
                                art.*
                           FROM li_lieferant li,
                                li_allg liallg,
                                ma_var_gebi_lief lief,
                                ma_gebinde gebi,
                                ma_hier_var_gebi_lief_dat ma,
                                (SELECT e.preord_dd_id, b.preord_avg_id,a.preord_id id_no,a.sales_desc id_description,
                                        a.store_capture_from st_cap_from,
                                        a.store_capture_to st_cap_to,
                                        a.store_sales_from st_sale_from,
                                        a.store_sales_to st_sale_to,
                                        c.projekt_name,DECODE (b.proj_typ,0, 'bbxd',1, 'bbxdauto',2, 'cs',3, 'bbxd_dsd',4, 'dsd') flowtype,
                                        b.art_nr, b.var var_nr,b.vk_gebi_nr sbn, b.ek_gebi_nr bbn,d.art_bez art_description,
                                        CASE WHEN b.proj_typ >= 3 THEN NULL
                                          else decode(e.store_delday, trunc(sysdate),e.store_delday,nvl(e.dc_delday,e.store_delday-1))
                                        end dc_del_day,
                                        e.store_delday st_del_day,
                                        g.bkz SID, g.bname store_desc,f.lager_lief_nr dc,f.soll_menge qty, h.uc4_verp_art pt
                                   FROM zb_pre_order a, zb_pre_order_avg b, zb_projekte_xd c, ma_ww_dat d,
                                        zb_pre_order_avg_deldays e, zb_pre_order_avg_dd_stores f,
                                        rt_bkz2 g, ma_gebi_log_dat h
                                  WHERE 1 = 1
                                    AND a.preord_id = ?
                                    AND a.preord_id = b.preord_id
                                    AND b.projekt_xd_id = c.projekt_xd_id
                                    AND b.art_nr = d.art_nr
                                    AND b.preord_avg_id = e.preord_avg_id
                                    AND TRUNC (SYSDATE) BETWEEN d.gueltig_ab AND d.gueltig_bis
                                    AND e.preord_dd_id = f.preord_dd_id
                                    AND f.hier_lfd = g.hier_lfd
                                    AND TRUNC (SYSDATE) BETWEEN g.gueltig_ab AND g.gueltig_bis
                                    AND b.art_nr = h.art_nr
                                    AND b.ek_gebi_nr = h.gebi_nr
                                    AND TRUNC (SYSDATE) BETWEEN h.gueltig_ab AND h.gueltig_bis) art
                          WHERE 1 = 1
                            AND gebi.art_nr = lief.art_nr
                            AND gebi.gebi_nr = lief.gebi_nr
                            AND gebi.kz_ek = 1
                            AND lief.lief_nr = liallg.lief_nr
                            AND lief.lief_nr = li.lief_nr
                            AND liallg.loesch_kz = 0
                            AND lief.art_nr = ma.art_nr
                            AND lief.var = ma.var
                            AND lief.gebi_nr = ma.gebi_nr
                            AND lief.lief_nr = ma.lief_nr
                            AND ma.art_nr = art.art_nr
                            AND ma.var = art.var_nr
                            AND ma.gebi_nr = art.bbn
                            AND (ma.hier_lfd = 0 OR ma.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE zv.kz_aktiv = 1))
                            AND ma.sperr_stat <= 2
                            AND NOT EXISTS (SELECT zl.lief_nr FROM zb_laeger zl WHERE zl.lief_nr = ma.lief_nr)
                            AND NOT EXISTS (
                                  SELECT ats.wert_von
                                     FROM am_t_steuerung ats
                                    WHERE TO_NUMBER (wert_von) = ma.lief_nr
                                      AND UPPER (dg_name) LIKE '%MDL%')
                            AND liallg.lief_art NOT IN ('I', 'L')
                            AND NOT EXISTS (SELECT zl.lief_nr FROM zb_laeger zl WHERE zl.lief_nr = li.lief_nr)
                            AND TRUNC (SYSDATE) BETWEEN TRUNC (liallg.gueltig_ab) AND TRUNC (liallg.gueltig_bis)
                            AND ma.sperr_stat = 0
               )
                WHERE 1 = 1 
                  AND rn = 1
       ) mddata,
       (SELECT lief_nr, preord_dd_id
          FROM zb_pre_order_supp_qty a
         WHERE 1 = 1 
           AND ordered_qty > 0) podata
WHERE 1 = 1 AND podata.preord_dd_id(+) = mddata.preord_dd_id
order by art_nr, var_nr, sbn, bbn, dc_del_day, SID, st_del_day"""
}