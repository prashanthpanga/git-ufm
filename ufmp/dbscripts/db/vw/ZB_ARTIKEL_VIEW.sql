PROMPT Creating View ZB_ARTIKEL_VIEW

CREATE OR REPLACE VIEW ZB_ARTIKEL_VIEW
 AS SELECT maj.ART_NR,
maj.ART_BEZ,
max.VAR,
max.sorten_text || max.groessen_text var_bez,
max.sorten_text,
max.groessen_text,
map.GEBI_NR,
map.gebi,
sgnr sg_nummer,
maj.urb_eksg eksg,
maj.var_aufl_kz,
map.kz_vk,
map.kz_ek,
maj.gueltig_ab   maj_gueltig_ab,
maj.gueltig_bis  maj_gueltig_bis,
max.gueltig_ab   max_gueltig_ab,
max.gueltig_bis  max_gueltig_bis,
mam.gueltig_ab   mam_gueltig_ab,
mam.gueltig_bis  mam_gueltig_bis,
maj.inh_ek_inh_vk_sl kgpiece,
maj.um4_whg||'/'||um4_wg||'/'||um4_wug  as merchandiseGroup,   
sg.cfa cfa
from
ma_ww_dat maj,
ma_var_dat max,
ma_gebinde map,
ma_var_Gebi may,
ma_gebi_log_dat MAM,
ZB_SORTGROUP_CFA SG
where  maj.art_nr   = max.art_nr
and   maj.art_nr   = map.art_nr
and   maj.art_nr   = may.art_nr
and   maj.art_nr   = mam.art_nr
and   map.loesch_Dat is null
and maj.urb_eksg in (select eksg from zb_eksg_xd) 
and   (maj.var_aufl_kz = 1 or (maj.var_aufl_kz = 0 and max.var=1) or ( mam.uc4_verp_art 
            in (select wert_von from am_t_steuerung a
                where  a.pg_name ='MA'
                and    a.dg_name='PACK_TYPE_MIXED_ARTICLE')))
and   may.gebi_nr = map.gebi_nr
and   may.gebi_nr = mam.gebi_nr
and   may.var     = max.var
and   sg.art_nr(+)   = max.art_nr
and   sg.var(+)      = max.var
and   sg.gebi_nr(+)  = may.gebi_nr
and   sg.eksg(+)     = maj.urb_eksg
and   exists(select 1 from ma_hiezu_artikel mbq
                where mbq.art_nr = maj.art_nr
                and   trunc(sysdate+1) between mbq.gueltig_ab and mbq.gueltig_bis
                and   hier_lfd > 0);
/
