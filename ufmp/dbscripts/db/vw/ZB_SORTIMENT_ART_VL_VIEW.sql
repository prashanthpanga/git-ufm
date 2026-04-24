-- Start of DDL Script for View ZB.ZB_SORTIMENT_ART_VL_VIEW
-- Generated 27.08.2007 14:51:41 from ZB@DE_CB_EW_720

Prompt Creating view 'zb_sortiment_art_vl_view'

CREATE OR REPLACE VIEW zb_sortiment_art_vl_view 
AS
select
    zba.projekt_id id,
    zba.art_nr,
    zba.var,
    zba.gebi_nr,
    zba.lief_nr,
    zba.hier_lfd hier_lfd_vl,
    zba.projektartikel_lager_id,
    zba.projekt_art_vl_xd_id,
    zba.projektartikel_id,
    zba.vl,
    zba.disponierbar,
    zba.gueltig_ab,
    zba.gueltig_bis,
    zba.sperr_status,
    zba.export_kz verarb_kz,
    zbt.error_text error,
    zba.session_id,
    zba.aend_pers_nr
from
(select
    a1.projekt_xd_id projekt_id ,
    a1.art_nr,
    a1.var,
    a1.gebi_nr,
    hag.lief_nr,
    rwb.hier_lfd ,
    -1 projektartikel_lager_id,
    a2.projekt_art_vl_xd_id,
    a1.projektartikel_xd_id projektartikel_id,
    RWB.vl,
    decode(a2.export_kz,0,1,0) disponierbar,
    (case when a2.gueltig_bis > trunc(sysdate) then greatest(a2.gueltig_ab, trunc(sysdate+1)) else a2.gueltig_ab end) gueltig_ab,
    a2.gueltig_bis,
    a2.export_kz sperr_status,
    decode(a2.export_kz,2,0,a2.export_kz) export_kz,
    a2.export_session_id session_id,
    a1.aend_pers_nr
from
zb_projektartikel_xd a1,
ZB_PROJEKT_ART_VL_XD a2,
ZB_PROJEKTE_VL_XD a3,
zb_vl a4,
zb_laeger hag,
rt_vl2 RWB
where a1.projektartikel_xd_id = a2.projektartikel_xd_id
and   a2.projekt_vl_xd_id     = a3.projekt_vl_xd_id
and   a3.vl_id                = a4.vl_id
and   RWB.hier_lfd            = a4.hier_lfd
and   a2.export_kz in (0,2)
and   a2.gueltig_ab  between rwb.gueltig_ab and rwb.gueltig_bis) zba
left outer join ZB_T_EXPORTFEHLER zbt
on   zba.projekt_id = zbt.projekt_id
and  zba.art_nr   = zbt.art_nr
and  zba.var      = zbt.var
and  zba.gebi_nr  = zbt.gebi_nr
and  zba.lief_nr  = zbt.lief_nr
and  zba.hier_lfd = zbt.hier_lfd
/

-- End of DDL Script for View ZB.ZB_SORTIMENT_ART_VL_VIEW

