PROMPT Creating View 'ZB_ART_LIEF_VIEW'
CREATE OR REPLACE VIEW ZB_ART_LIEF_VIEW
 AS SELECT maj.ART_NR,
maj.ART_BEZ,
max.VAR,
max.sorten_text || max.groessen_text var_bez,
max.sorten_text,
max.groessen_text,
map.GEBI_NR,
map.gebi,
ma0.LIEF_NR,
--MBQ.hier_lfd,
maj.MDM_SORT_GRUPP_NR sg_nummer,
maj.urb_eksg eksg,
maj.var_aufl_kz,
mam.uc4_verp_art verp_art,
map.kz_ek,
map.kz_vk,
maj.gueltig_ab   maj_gueltig_ab,
maj.gueltig_bis  maj_gueltig_bis,
max.gueltig_ab   max_gueltig_ab,
max.gueltig_bis  max_gueltig_bis,
mam.gueltig_ab   mam_gueltig_ab,
mam.gueltig_bis  mam_gueltig_bis,
mbh.gueltig_ab   mbh_gueltig_ab,
mbh.gueltig_bis  mbh_gueltig_bis,
to_DAte('01.01.1900','dd.mm.yyyy')  mbq_gueltig_ab,
to_DAte('01.01.2949','dd.mm.yyyy')  mbq_gueltig_bis,
li.MATCH_NAME LI_MATCH_NAME,
li.MATCH_ORT LI_MATCH_ORT,
li.MATCH_NAME_ENG LI_MATCH_NAME_ENG
from
ma_lief mb4,
ma_ww_dat maj,
--ma_hiezu_artikel MBQ,
ma_var_dat max,
ma_gebinde map,
ma_var_gebi_lief ma0,
ma_gebi_log_dat MAM,
LI_LIEFERANT li,
MA_HIER_VAR_GEBI_LIEF_DAT mbh
where
      maj.art_nr   = max.art_nr
and   maj.art_nr   = map.art_nr
and   maj.art_nr   = mam.art_nr
and   maj.art_nr   = ma0.art_nr
and   maj.art_nr   = mbh.art_nr
--and   maj.art_nr   = MBQ.art_nr
and   maj.art_nr   = MB4.art_nr
and   map.loesch_Dat is null
and   ma0.loesch_dat is null
and   mb4.loesch_dat is null
--and   maj.urb_eksg in (165, 166)
and   (maj.var_aufl_kz = 1 or mam.uc4_verp_art in ('MP','MK'))
and   map.gebi_nr = mam.gebi_nr
and   ma0.gebi_nr = mam.gebi_nr
and   ma0.gebi_nr = map.gebi_nr
and   ma0.gebi_nr = mbh.gebi_nr
and   ma0.var     = max.var
and   ma0.lief_nr = mb4.lief_nr
and   ma0.lief_nr = mbh.lief_nr
and   ma0.var     = mbh.var
and   li.LIEF_NR  = mb4.LIEF_NR
and   mbh.hier_lfd = 0
and   mbh.sperr_stat in (0,2)
and   trunc(sysdate)+10 between mbh.gueltig_ab and mbh.gueltig_bis
and   exists (select art_nr from
                ma_hiezu_artikel MBQ
                where mbq.art_nr = maj.art_nr
                and   trunc(sysdate+1) --greatest(maj.gueltig_ab,max.gueltig_ab)
                      between mbq.gueltig_ab and mbq.gueltig_bis
                and   hier_lfd > 0)
/
