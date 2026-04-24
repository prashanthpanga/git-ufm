CREATE OR REPLACE TRIGGER hab_trg_09
 BEFORE
  INSERT OR DELETE OR UPDATE
 ON zb_bkz_verteilung
REFERENCING NEW AS NEW OLD AS OLD
 FOR EACH ROW
DECLARE
--* 	Changes for 212000 
--* 	Temp commit for 212000 
l_user VARCHAR2(20);
l_operation VARCHAR2(3);
  l_meldung                                                                                 VARCHAR2(32000);
  l_cur_date DATE;
  k_prio zb001k01.t_meldungs_prio;
  k_mld_typ zb001k01.t_meldungs_type;
  l_mld_typ VARCHAR2(200) := 'HAB_TRG_09';
  l_letz_aend_dat_new DATE;
  l_aend_pers_nr_new VARCHAR2(12);
  l_erst_dat_new DATE;
  l_erst_pers_nr_new VARCHAR2(12);
  l_ord_type         VARCHAR2(10) DEFAULT NULL;
  l_dist_type        VARCHAR2(10) DEFAULT NULL;
  l_trans_type       VARCHAR2(10) DEFAULT NULL;
  l_aend_pers_nr     VARCHAR2(12);
l_dist_date  zb_bestellung.liefer_dat%type;
l_ord_date   zb_bestellung.bestell_dat%type;
l_hier_lfd   zb_bestellung.hier_lfd%type; 
l_dc         zb_bestellung.lager_lief_nr%type; 
l_ord_nr     zb_bestellung.bestell_nr%type; 
l_projId     zb_bestellung.projekt_xd_id%type; 
l_eksg_xd_id     zb_bestellung.eksg_xd_id%type; 

C_STOC_ORD_TYPE VARCHAR2(10)  DEFAULT 'STOC';

C_MDLS_WA_TYPE VARCHAR2(30)  DEFAULT 'MDLS-WA';

l_STOC_MOVEMENT_OFF     VARCHAR2(2000) := c02k01.c02p01_get_par_c('ZB','STOC_MOVEMENT_OFF',NULL);

BEGIN

if    (updating) then  l_operation := 'UPD';
elsif (deleting) then  l_operation := 'DEL';
else                 l_operation := 'INS';
end if;

-- BESTIMMEN REVISIONSINFORMATIONEN
rt900p00
(l_operation,
NULL,  -- =null, wenn nicht vorhanden :old.letz_aend_dat,
NULL,  -- =null, wenn nicht vorhanden :old.aend_pers_nr,
NULL,  -- =null, wenn nicht vorhanden :new.aend_pers_nr,
NULL,  -- =null, wenn nicht vorhanden :new.letz_aend_dat,
NULL,  -- =null, wenn nicht vorhanden :new.erst_pers_nr
NULL,  -- =null, wenn nicht vorhanden :new.erst_dat
l_aend_pers_nr_new,
l_letz_aend_dat_new,
l_erst_pers_nr_new,
l_erst_dat_new,
l_user,
l_cur_date);

/*
if (inserting) or (updating) then
:new.aend_pers_nr  := l_aend_pers_nr_new;
:new.letz_aend_dat := l_letz_aend_dat_new;
--    :new.erst_pers_nr  := l_erst_pers_nr_new; --auskomment. wenn nicht vorh.
--    :new.erst_dat      := l_erst_dat_new ;    --auskomment. wenn nicht vorh.
end if;
*/



/* find the purchage order type */
IF l_STOC_MOVEMENT_OFF='N' THEN

    begin
    select o.bestell_typ,o.bestell_nr into l_ord_type ,l_ord_nr
    from zb_bestellung o
    where 1=1 
    and o.tid= :new.TID_LIEF;
    exception
    when others then
    null;
    end;

/* find the distribution  type */
    begin
    select d.bestell_typ , d.liefer_dat,d.bestell_dat,d.hier_lfd,d.lager_lief_nr,d.projekt_xd_id,d.eksg_xd_id
    into l_dist_type ,l_dist_date,l_ord_date,l_hier_lfd,l_dc,l_projId,l_eksg_xd_id
    from zb_bestellung d
    where 1=1 
    and d.tid= :new.TID;
    exception
    when others then
    null;
    end;

l_aend_pers_nr   := :new.AEND_PERS_NR;

if (l_aend_pers_nr =C_MDLS_WA_TYPE  ) then
l_trans_type   :=  l_aend_pers_nr;
else 
l_trans_type   :=  l_dist_type;
    END IF ;
    BEGIN
      IF ( (l_ord_type = C_STOC_ORD_TYPE or l_aend_pers_nr =C_MDLS_WA_TYPE ) AND ( (inserting) OR (updating) ) ) THEN
        INSERT
        INTO zb_art_stock_movement
          (
            ID ,
            ZASM_OPERATION ,
            ZASM_ORACLE_USER ,
            ZASM_DATETIME ,
            ZASM_APPLN ,
            ART_NR ,
            VAR ,
			GEBI_NR ,
            PROJEKTARTIKEL_XD_ID ,
            SUBSYS_ART_NR ,
            EKSG_XD_ID ,
            ERST_PERS_NR ,
            ERST_DAT ,
            AEND_PERS_NR ,
            LETZ_AEND_DAT ,
            DIST_TID ,
            ORDER_TID ,
            SOLL_MENGE_1 ,
            AKT_MENGE_1 ,
            BESTELL_TYP ,
            BESTELL_NR ,
            LIEFER_DAT ,
            BESTELL_DAT ,
            LAGER_LIEF_NR ,
            HIER_LFD ,
            PROJEKT_XD_ID ,
            MARKT_BESTELL_POS_1 ,
            MARKT_BESTELL_NR_1 ,
            STATUS ,
            STATUS_EXPORT_STORE ,
            STATUS_EXPORT_MDLS ,
            WA_MENGE ,
            WA_BOX
)
values 
(
zb_art_stock_movement_SEQ.nextval,

l_operation,
l_user,
l_cur_date,
/* Achtung, richtiges Applikationskuerzel eintragen */
'ZB',

:new.ART_NR,
:new.VAR,
:new.GEBI_NR,
:new.PROJEKTARTIKEL_XD_ID,
:new.SUBSYS_ART_NR ,
l_eksg_xd_id,

:new.ERST_PERS_NR,
:new.ERST_DAT,
:new.AEND_PERS_NR,
:new.LETZ_AEND_DAT,

:new.TID,
:new.TID_LIEF,
:new.SOLL_MENGE_1 , 
:new.AKT_MENGE_1,
l_trans_type,
l_ord_nr,
l_dist_date,
l_ord_date,
l_dc,
l_hier_lfd,
l_projId,
:new.MARKT_BESTELL_POS_1,
:new.MARKT_BESTELL_NR_1
,:new.STATUS                         
,:new.STATUS_EXPORT_STORE            
,:new.STATUS_EXPORT_MDLS  
,:new.WA_MENGE
,:new.WA_BOX
);
      END IF;
    EXCEPTION
    WHEN OTHERS THEN
      l_meldung := ('zb_art_stock_movement => ['||:new.ART_NR || ']' || '['||:new.VAR || ']' || '['||:new.GEBI_NR || ']' || '['||:new.PROJEKTARTIKEL_XD_ID || ']' || '['||:new.SUBSYS_ART_NR || ']' || '['||:new.ERST_PERS_NR || ']' || '['||:new.ERST_DAT || ']' || '['||:new.AEND_PERS_NR || ']' || '['||:new.LETZ_AEND_DAT || ']' || '['||:new.TID || ']' || '['||:new.TID_LIEF || ']' || '['||:new.SOLL_MENGE_1 || ']' || '['||:new.AKT_MENGE_1 || ']' || '['||:new.MARKT_BESTELL_POS_1 || ']' || '['||:new.MARKT_BESTELL_NR_1 || ']' || '['||:new.STATUS || ']' || '['||:new.STATUS_EXPORT_STORE || ']' || '['||:new.STATUS_EXPORT_MDLS || ']' || '['||:new.WA_MENGE || ']' || '['||:new.WA_BOX || ']');
      ZB010K01.log_msg(l_mld_typ ,l_meldung ,k_prio.ERROR);
      l_meldung := BD900K00.BD901P00_Meldung_holen('HAB_TRG_09_ZBASM', '009', 'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
      raise_application_error(-20001, l_meldung);
    END;

	END IF;

    BEGIN
/* Nur bei Update und Delete muss ein Journalsatz geschrieben werden */
IF (updating) OR (deleting) THEN
/* Hier muss bei jedem Trigger der Tabellenname angepasst werden */
INSERT INTO ZB_BKZ_VERTEILUNG_JN
(
JN_OPERATION,
JN_ORACLE_USER,
JN_DATETIME,
JN_APPLN,
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
TID,
TID_LIEF,
ART_NR,
VAR,
GEBI_NR,
SUBSYS_ART_NR,
SOLL_MENGE_1,
SOLL_MENGE_2,
SOLL_MENGE_3,
SOLL_MENGE_4,
AKT_MENGE_1,
AKT_MENGE_2,
AKT_MENGE_3,
AKT_MENGE_4,
LETZTE_GES_MENGE,
MARKT_BESTELL_POS_1,
MARKT_BESTELL_POS_2,
MARKT_BESTELL_POS_3,
MARKT_BESTELL_POS_4,
MARKT_BESTELL_NR_1,
MARKT_BESTELL_NR_2,
MARKT_BESTELL_NR_3,
MARKT_BESTELL_NR_4,
MIAB_MENGE,
VIELFACH_KZ,
GESPERRT,
VERTEIL_KZ,
STATUS,
EXPORT_NUMMER,
STATUS_EXPORT_STORE,
STATUS_EXPORT_MDLS,
ERST_PERS_NR,
ERST_DAT,
AEND_PERS_NR,
LETZ_AEND_DAT,
MARKT_BESTELL_ART_XD_ID,
MARKT_BESTELL_ART_LIEF_XD_ID,
PROJEKTARTIKEL_XD_ID,
MARKT_BESTELL_XD_ID,
BESTELLUNG_XD_ID,
MARKT_BEST_DAT_STATUS_XD_ID,
MARKT_BESTELL_VORBEST_XD_ID,
VORBEST_ART_XD_ID,
BESTELLUNG_ZUGEORDNET,
WA_MENGE,
WA_BOX,
VK_SKU_GEBI_NR
)
VALUES
(
l_operation,
l_user,
l_cur_date,
/* Achtung, richtiges Applikationskuerzel eintragen */
'ZB',
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
:old.TID,
:old.TID_LIEF,
:old.ART_NR,
:old.VAR,
:old.GEBI_NR,
:old.SUBSYS_ART_NR,
:old.SOLL_MENGE_1,
:old.SOLL_MENGE_2,
:old.SOLL_MENGE_3,
:old.SOLL_MENGE_4,
:old.AKT_MENGE_1,
:old.AKT_MENGE_2,
:old.AKT_MENGE_3,
:old.AKT_MENGE_4,
:old.LETZTE_GES_MENGE,
:old.MARKT_BESTELL_POS_1,
:old.MARKT_BESTELL_POS_2,
:old.MARKT_BESTELL_POS_3,
:old.MARKT_BESTELL_POS_4,
:old.MARKT_BESTELL_NR_1,
:old.MARKT_BESTELL_NR_2,
:old.MARKT_BESTELL_NR_3,
:old.MARKT_BESTELL_NR_4,
:old.MIAB_MENGE,
:old.VIELFACH_KZ,
:old.GESPERRT,
:old.VERTEIL_KZ,
:old.STATUS,
:old.EXPORT_NUMMER,
:old.STATUS_EXPORT_STORE,
:old.STATUS_EXPORT_MDLS,
:old.ERST_PERS_NR,
:old.ERST_DAT,
:old.AEND_PERS_NR,
:old.LETZ_AEND_DAT,
:old.MARKT_BESTELL_ART_XD_ID,
:old.MARKT_BESTELL_ART_LIEF_XD_ID,
:old.PROJEKTARTIKEL_XD_ID,
:old.MARKT_BESTELL_XD_ID,
:old.BESTELLUNG_XD_ID,
:old.MARKT_BEST_DAT_STATUS_XD_ID,
:old.MARKT_BESTELL_VORBEST_XD_ID,
:old.VORBEST_ART_XD_ID,
0,
:old.WA_MENGE,
:old.WA_BOX,
:old.VK_SKU_GEBI_NR
);
END IF;
    EXCEPTION
    WHEN OTHERS THEN
      l_meldung :=('ZB_BKZ_VERTEILUNG_JN => ['||:old.TID || ']' || '['||:old.TID_LIEF || ']' || '['||:old.ART_NR || ']' || '['||:old.VAR || ']' || '['||:old.GEBI_NR || ']' || '['||:old.SUBSYS_ART_NR || ']' || '['||:old.SOLL_MENGE_1 || ']' || '['||:old.SOLL_MENGE_2 || ']' || '['||:old.SOLL_MENGE_3 || ']' || '['||:old.SOLL_MENGE_4 || ']' || '['||:old.AKT_MENGE_1 || ']' || '['||:old.AKT_MENGE_2 || ']' || '['||:old.AKT_MENGE_3 || ']' || '['||:old.AKT_MENGE_4 || ']' || '['||:old.LETZTE_GES_MENGE || ']' || '['||:old.MARKT_BESTELL_POS_1 || ']' || '['||:old.MARKT_BESTELL_POS_2 || ']' || '['||:old.MARKT_BESTELL_POS_3 || ']' || '['||:old.MARKT_BESTELL_POS_4 || ']' || '['||:old.MARKT_BESTELL_NR_1 || '['||:old.MARKT_BESTELL_NR_2 || ']' || '['||:old.MARKT_BESTELL_NR_3 || ']' || '['||:old.MARKT_BESTELL_NR_4 || ']' || '['||:old.MIAB_MENGE || ']' || '['||:old.VIELFACH_KZ || ']' || '['||:old.STATUS || ']' || '['||:old.EXPORT_NUMMER || ']' || '['|| :old.STATUS_EXPORT_STORE || ']' || '['||:old.STATUS_EXPORT_MDLS || ']' || '['
      ||:old.ERST_PERS_NR || ']' || '['||:old.ERST_DAT || ']' || '['||:old.AEND_PERS_NR || ']' || '['||:old.LETZ_AEND_DAT ||']' || '['||:old.MARKT_BESTELL_ART_XD_ID || ']' || '['||:old.MARKT_BESTELL_ART_LIEF_XD_ID || ']' || '['||:old.PROJEKTARTIKEL_XD_ID || ']' || '['||:old.MARKT_BESTELL_XD_ID || ']' || '['||:old.BESTELLUNG_XD_ID || ']' || '['||:old.MARKT_BEST_DAT_STATUS_XD_ID || ']' || '['||:old.MARKT_BESTELL_VORBEST_XD_ID || ']' || '['||:old.VORBEST_ART_XD_ID || ']' || '['||:old.BESTELLUNG_ZUGEORDNET || ']' || '['||:old.WA_MENGE || ']' || '['||:old.WA_BOX || ']' );
      ZB010K01.log_msg(l_mld_typ ,l_meldung ,k_prio.ERROR);
      l_meldung := BD900K00.BD901P00_Meldung_holen('HAB_TRG_09_ZBVJ', '009', 'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
    END;
  EXCEPTION
  WHEN OTHERS THEN
    l_meldung := BD900K00.BD901P00_Meldung_holen('HAB_TRG_09_MAIN', '009', 'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END HAB_TRG_09;
/
