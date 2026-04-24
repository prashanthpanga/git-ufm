PROMPT Creating view 'zb_lieferant_short_view'

CREATE OR REPLACE VIEW zb_lieferant_short_view (
   lief_nr,
   lief_match_name,
   lief_match_ort,
   lief_match_name_eng,
   eksg,
   gueltig_ab,
   gueltig_bis,
   eksg_gueltig_ab,
   eksg_gueltig_bis,
   adr_sl )
AS
select
  LIEF_NR,
  LIEF_MATCH_NAME,
  LIEF_MATCH_ORT,
  LIEF_MATCH_NAME_ENG,
  eksg,
  gueltig_Ab,
  gueltig_bis,
  eksg_gueltig_ab,
  eksg_gueltig_bis,
  adr_sl
from
(
SELECT 
  lml.LIEF_NR,
  nvl(w01.organisation_zusatz,  lml.match_name )    LIEF_MATCH_NAME,
  lml.match_ort      LIEF_MATCH_ORT,
  lml.match_name_eng LIEF_MATCH_NAME_ENG,
  ln0.urb_eksg eksg,
  w01.gueltig_ab   gueltig_ab,
  w01.gueltig_bis  gueltig_bis,
  ln0.gueltig_ab   eksg_gueltig_ab,
  ln0.gueltig_bis  eksg_gueltig_bis,
  lml.w11_adr_sl adr_sl
from li_lieferant lml,
     bd_adressen w01,
     li_lts_allg ln0
where lml.w11_adr_sl = w01.adr_sl
and   lml.lief_nr    = ln0.lief_nr
and   ln0.lts_nr     = 1)
/
