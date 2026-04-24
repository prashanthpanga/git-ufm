package net.metrosystems.ufm.common.webservice

import java.sql.ResultSet

import scala.collection.JavaConversions.asJavaList

import org.springframework.scala.jdbc.core.JdbcTemplate

import com.fasterxml.jackson.annotation.JsonProperty

import net.metrosystems.base.web.RootApp

class WHOrdersGlue {
  var jdbcTemplate: JdbcTemplate = _

  def getOrdersForDC(dc: Int, noOfDays: Int =3): WHOrders = {

    val ol = new WHOrders()

    try {
      jdbcTemplate = new JdbcTemplate(RootApp.datasource);
      val mapping = (rs: ResultSet, i: Int) => new Order(
        rs.getInt("lager_lief_nr"),
        rs.getString("iln_nr"),
        rs.getInt("lief_nr"),
        rs.getString("match_name"),
        rs.getString("liefer_dat"),
        rs.getLong("bestell_nr"),
        rs.getInt("art_nr"),
        rs.getString("art_bez"),
        rs.getInt("var"),
        rs.getInt("bbn"),
        rs.getInt("subsys_art_nr"),
        rs.getLong("article_category_number"),
        rs.getString("buying_bdl_ean"),
        rs.getString("selling_bdl_ean"),
        rs.getFloat("best_menge"),
        rs.getFloat("box"),
        rs.getFloat("bas_price_content"),
        rs.getString("bas_price_cont_measure_unit"),
        rs.getString("country_of_orig"),
        rs.getString("flow_type"))
       
      val orderList = jdbcTemplate.queryAndMap(sql, noOfDays, dc, noOfDays, dc)(mapping)
      ol.setOrders(asJavaList(orderList.toList))

    } catch {
      case t: Throwable => t.printStackTrace() // TODO: handle error
    } 
    ol
  }

  
  val sql = """
select lager_lief_nr,
iln_nr,
lief_nr,
match_name,
liefer_dat,
bestell_nr,
art_nr,
art_bez,
var,
bbn,
subsys_art_nr,
article_category_number,
buying_bdl_ean,
selling_bdl_ean,
best_menge,box,bas_price_content,bas_price_cont_measure_unit,country_of_orig,flow_type
from (select lager_lief_nr,iln_nr,lief_nr,match_name, liefer_dat, bestell_nr,
flow_type,art.art_nr,art_bez,art.var,bbn,subsys_art_nr,
article_category_number,buying_bdl_ean,LISTAGG(i.ean,' ') WITHIN GROUP (ORDER BY art.art_nr) AS selling_bdl_ean
,best_menge,bas_price_content,bas_price_cont_measure_unit,country_of_orig,box
from  (
select a.lager_lief_nr,
f.iln_nr,
a.lief_nr,
b.match_name, TO_char(a.liefer_dat,'dd.mm.yyyy') liefer_dat , a.bestell_nr,decode(a.bestell_typ, 'STOC','CS','BBXD') flow_type, c.art_nr,d.art_bez, c.var, c.gebi_nr bbn,c.subsys_art_nr,
to_number(ltrim(to_char(d.um4_whg,'000'),' ')||ltrim(to_char(d.um4_wg,'00'),' ')||ltrim(to_char(d.um4_wug,'00'),' '))  as ARTICLE_CATEGORY_NUMBER, e.ean buying_bdl_ean,  c.bestell_menge best_menge,
bas_price_content,bas_price_cont_measure_unit,country_of_orig, (select case when (c02k01.c02p01_get_par_c ('ZB','CONSIDER_EXP_BOXES','N')='J') then
zb150k01.getBoxSize(trunc(sysdate),c.art_nr, c.var, c.gebi_nr, vl.hier_lfd,a.lief_nr,c.bestell_menge,a.bestell_typ)
ELSE
c.bestell_menge/zb020k01.get_miab_menge (c.art_nr, c.var, c.gebi_nr, vl.hier_lfd, a.lager_lief_nr, trunc(a.liefer_dat))
end from dual ) box  
from zb_bestellung a, li_lieferant b, zb_lief_bestellung c, ma_ww_dat d, ma_ean_best_dat e, li_allg f,zb_vl vl,AR_VARIANT_DATA ar
where TRUNC(a.liefer_dat) BETWEEN TRUNC(sysdate) AND TRUNC(sysdate)+?
and a.lief_nr = b.lief_nr
and a.tid = c.tid
and nvl(c.bestell_menge,0) >0
and c.art_nr = d.art_nr
and ar.article_no=c.art_nr
and c.var = ar.variant_no
and  ar.valid_to>=trunc(sysdate)
and ar.valid_from<=trunc(sysdate)
and trunc(sysdate) between d.gueltig_ab and d.gueltig_bis
and c.art_nr = e.art_nr
and c.var = e.var
and c.gebi_nr = e.gebi_nr
and a.lief_nr = e.lief_nr
and a.bestell_status not in ('DEL','NEW','NOTIFIED','CLO' )
and a.bestell_typ = 'STOC'
and trunc(sysdate) between e.gueltig_ab and e.gueltig_bis
and a.lager_lief_nr = f.lief_nr
and trunc(sysdate) between f.gueltig_ab and f.gueltig_bis
and vl.kz_aktiv=1 and vl.sub_in_hier_lfd is null
and a.lager_lief_nr = ?

UNION 
 select a.lager_lief_nr,f.iln_nr, a.lief_nr,b.match_name,TO_char(a.liefer_dat,'dd.mm.yyyy')liefer_dat , a.bestell_nr,decode(a.bestell_typ, 'STOC','CS','BBXD') flow_type, c.art_nr,d.art_bez, c.var, c.gebi_nr bbn,g.subsys_art_nr,
to_number(ltrim(to_char(d.um4_whg,'000'),' ')||ltrim(to_char(d.um4_wg,'00'),' ')||ltrim(to_char(d.um4_wug,'00'),' ')) as ARTICLE_CATEGORY_NUMBER,  e.ean buying_bdl_ean, sum(g.akt_menge_1)best_menge, 
bas_price_content,bas_price_cont_measure_unit,country_of_orig,sum(( select case when 
zb020k01.get_miab_menge (c.art_nr, c.var, c.gebi_nr, vl.hier_lfd, a.lager_lief_nr, TRUNC(a.liefer_dat)) >0 then
sum(g.akt_menge_1)/zb020k01.get_miab_menge (c.art_nr, c.var, c.gebi_nr, vl.hier_lfd, a.lager_lief_nr, TRUNC(a.liefer_dat))
ELSE
sum(g.akt_menge_1) end from dual) ) box 
from zb_bestellung a, li_lieferant b, zb_lief_bestellung c, ma_ww_dat d, ma_ean_best_dat e, li_allg f, zb_bkz_verteilung g, zb_vl vl,AR_VARIANT_DATA ar
where TRUNC(a.liefer_dat) BETWEEN TRUNC(sysdate) AND TRUNC(sysdate)+?
and a.lief_nr = b.lief_nr
and a.tid = c.tid
and c.art_nr = d.art_nr
and ar.article_no=c.art_nr
and c.var = ar.variant_no
and  ar.valid_to>=trunc(sysdate)
and ar.valid_from<=trunc(sysdate)
and trunc(sysdate) between d.gueltig_ab and d.gueltig_bis
and c.art_nr = e.art_nr
and c.var = e.var
and c.gebi_nr = e.gebi_nr
and a.lief_nr = e.lief_nr
and a.bestell_status not in ('DEL','NEW','NOTIFIED','CLO' )
and a.bestell_typ in ('BBSU','RUSU')
and trunc(sysdate) between e.gueltig_ab and e.gueltig_bis
and a.lager_lief_nr = f.lief_nr
and trunc(sysdate) between f.gueltig_ab and f.gueltig_bis
and a.tid = g.tid_lief
and c.tid = g.tid_lief
and c.projektartikel_xd_id=g.projektartikel_xd_id
and nvl(g.akt_menge_1, 0) > 0
AND vl.kz_aktiv         =1
AND vl.sub_in_hier_lfd IS NULL
and a.lager_lief_nr = ?
group by a.lager_lief_nr,f.iln_nr, a.lief_nr,b.match_name, a.liefer_dat, a.bestell_nr,decode(a.bestell_typ, 'STOC','CS','BBXD'), c.art_nr,d.art_bez, c.var, c.gebi_nr,g.subsys_art_nr,
to_number(ltrim(to_char(d.um4_whg,'000'),' ')||ltrim(to_char(d.um4_wg,'00'),' ')||ltrim(to_char(d.um4_wug,'00'),' ')), e.ean, vl.hier_lfd
,bas_price_content,bas_price_cont_measure_unit,country_of_orig)  art  LEFT OUTER JOIN ma_ean_kons_dat i
on
i.art_nr = art.art_nr
and i.var = art.var
and i.gebi_nr = art.bbn
and trunc(sysdate) between i.gueltig_ab and i.gueltig_bis
where 1=1
group by lager_lief_nr,iln_nr,lief_nr,match_name, liefer_dat, bestell_nr,
flow_type,art.art_nr,art_bez,art.var,bbn,subsys_art_nr,
article_category_number,buying_bdl_ean,best_menge,bas_price_content,bas_price_cont_measure_unit,country_of_orig,box)

"""

}