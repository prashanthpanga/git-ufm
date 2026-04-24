PROMPT Creating View 'ZB_LIEFERANT_VIEW'

CREATE OR REPLACE VIEW ZB_LIEFERANT_VIEW
 AS SELECT lief_nr,
       ILN_NR,
       EDI_KZ,
       w01_adr_sl adr_sl,
       lief_match_name,
       lief_match_ort,
       lief_match_name_eng,
       W02.name komm_partner_name,
       W02.vorwahl_tel komm_partner_vorwahl_tel,
       W02.tel komm_partner_tel,
       W02.vorwahl_fax komm_partner_vorwahl_fax,
       W02.fax komm_partner_fax,
       W02.mobil_tel komm_partner_mobil_tel,
       W02.email komm_partner_email,
       W02.bemerkung komm_partner_bemerkung,
       W02.W11_ADR_SL komm_partner_W11_ADR_SL,
       W02.KOMM_PARTNER_DEF KOMM_PARTNER_DEF,
       W02.NAME_ZUSATZ komm_partner_NAME_ZUSATZ,
       W02.NAME_ZUSATZ_2 komm_partner_NAME_ZUSATZ_2,
       W02.VORW_LAND_TEL komm_partner_VORW_LAND_TEL,
       W02.VORW_LAND_FAX komm_partner_VORW_LAND_FAX,
       W02.VORW_LAND_FAX_2 komm_partner_VORW_LAND_FAX_2,
       W02.FAX_2 komm_partner_FAX_2,
       W02.CC_EMAIL_ADR  komm_partner_CC_EMAIL_ADR,
       W02.LAND_VORW_MOBIL komm_partner_LAND_VORW_MOBIL,
       W02.LAND_VORW_MODEM  komm_partner_LAND_VORW_MODEM,
       W02.VORW_MODEM  komm_partner_VORW_MODEM,
       W02.VORW_FAX_2  komm_partner_VORW_FAX_2,
       W02.KENNZEICHEN_VL komm_partner_KENNZEICHEN_VL,
       W02.TITEL komm_partner_TITEL,
       W02.FUNKTION komm_partner_FUNKTION,
       W02.WEBSITE_URL komm_partner_WEBSITE_URL,
       komm_partner_adr_art,
       --komm_partner_Adressart,
       adress_anrede,
       adress_firma,
       adress_name,
       adress_strasse,
       adress_haus_nr,
       adress_ort,
       adress_plz_str,
       adress_postfach,
       adress_plz_postfach,
       adress_name_matchcode,
       adress_str_matchcode,
       adress_ort_matchcode,
       nvl(W02.gueltig_ab, adress_gueltig_ab)  komm_partner_gueltig_ab,
       nvl(W02.gueltig_bis, adress_gueltig_bis) komm_partner_gueltig_bis,
       adress_gueltig_ab,
       adress_gueltig_bis,
       lm8_gueltig_ab,
       lm8_gueltig_bis
from
(SELECT lml.lief_nr,
       lm8.iln_nr,
       lm8.edi_kz,
       w01.adr_sl w01_adr_sl,
      (
      CASE
        WHEN c02k01.c02p01_get_par_c ('ZB','LIEF_MATCH_NAME','N') = 'J'
        THEN lml.match_name
        ELSE NVL(w01.organisation_zusatz, lml.match_name )
      END)lief_match_name,
      --      NVL(w01.organisation_zusatz, lml.match_name ) lief_match_name,
       lml.match_ort  lief_match_ort,
       lml.match_name_eng lief_match_name_eng,
       W01.adr_art komm_partner_adr_art,
       --rv_meaning  komm_partner_Adressart,
       W01.anrede adress_anrede,
       W01.firma adress_firma,
       W01.name adress_name,
       W01.strasse adress_strasse,
       W01.haus_nr adress_haus_nr,
       W01.ort adress_ort,
       W01.plz_str adress_plz_str,
       W01.postfach adress_postfach,
       W01.plz_postfach adress_plz_postfach,
       W01.name_matchcode adress_name_matchcode,
       W01.str_matchcode adress_str_matchcode,
       W01.ort_matchcode adress_ort_matchcode,
       W01.gueltig_ab adress_gueltig_ab,
       W01.gueltig_bis adress_gueltig_bis,
       lm8.gueltig_ab lm8_gueltig_ab,
       lm8.gueltig_bis lm8_gueltig_bis
FROM  li_lieferant lml,
      li_allg LM8,
      bd_adressen W01
      --,cg_ref_Codes cg
where lml.w11_adr_sl  = W01.adr_sl
and   lml.lief_nr     = lm8.lief_nr
--and   W01.adr_art     = cg.rv_low_value
--and   cg.rv_domain    = 'ADRESS_ART'
--and   cg.sprach_kz    = 'GER'
) lie
left outer join bd_kommunikation W02
on  lie.w01_adr_sl  = W02.w11_adr_sl
and bemerkung = 'UFM'
/

