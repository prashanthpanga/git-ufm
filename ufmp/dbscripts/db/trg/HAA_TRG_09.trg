create or replace
TRIGGER HAA_TRG_09
 BEFORE DELETE OR INSERT OR UPDATE
 ON ZB_BESTELLUNG
 FOR EACH ROW
DECLARE
l_user VARCHAR2(20);
l_operation VARCHAR2(3);
l_meldung VARCHAR2(500);
l_cur_date date;

l_letz_aend_dat_new date;
l_aend_pers_nr_new varchar2(12);
l_erst_dat_new date;
l_erst_pers_nr_new varchar2(12);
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

/* Nur bei Update und Delete muss ein Journalsatz geschrieben werden */
IF (updating) OR (deleting) THEN
/* Hier muss bei jedem Trigger der Tabellenname angepasst werden */
INSERT INTO ZB_BESTELLUNG_JN
(
JN_OPERATION,
JN_ORACLE_USER,
JN_DATETIME,
JN_APPLN,
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
TID,
BESTELL_NR,
BESTELL_TYP,
BESTELL_DAT,
LIEFER_DAT,
ERSTE_ZWEITE_LIEF_KZ,
LIEF_NR,
LAGER_LIEF_NR,
STATUS,
BESTELL_STATUS,
BESTELL_ART,
EKSG_XD_ID,
PROJEKT_XD_ID,
PROJEKT_VL_XD_ID,
HIER_LFD,
HIER_LFD_VL,
ZEITPUNKT_MARKT_IMPORT,
LIEFER_DAT_NAECHST,
LIEF_DAT_NAECHST_MARKT_ABW,
FAX_STATUS,
KOMMENTAR,
ERST_PERS_NR,
ERST_DAT,
AEND_PERS_NR,
LETZ_AEND_DAT,
MARKT_BEST_DAT_STATUS_XD_ID,
MARKT_BEST_LIEF_XD_ID,
BESTELLUNG_XD_ID,
MARKT_BESTELL_XD_ID,
VORBEST_XD_ID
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
:old.BESTELL_NR,
:old.BESTELL_TYP,
:old.BESTELL_DAT,
:old.LIEFER_DAT,
:old.ERSTE_ZWEITE_LIEF_KZ,
:old.LIEF_NR,
:old.LAGER_LIEF_NR,
:old.STATUS,
:old.BESTELL_STATUS,
:old.BESTELL_ART,
:old.EKSG_XD_ID,
:old.PROJEKT_XD_ID,
:old.PROJEKT_VL_XD_ID,
:old.HIER_LFD,
:old.HIER_LFD_VL,
:old.ZEITPUNKT_MARKT_IMPORT,
:old.LIEFER_DAT_NAECHST,
:old.LIEF_DAT_NAECHST_MARKT_ABW,
:old.FAX_STATUS,
:old.KOMMENTAR,
:old.ERST_PERS_NR,
:old.ERST_DAT,
:old.AEND_PERS_NR,
:old.LETZ_AEND_DAT,
:old.MARKT_BEST_DAT_STATUS_XD_ID,
:old.MARKT_BEST_LIEF_XD_ID,
:old.BESTELLUNG_XD_ID,
:old.MARKT_BESTELL_XD_ID,
:old.VORBEST_XD_ID
);
END IF;
EXCEPTION WHEN OTHERS THEN
l_meldung :=
BD900K00.BD901P00_Meldung_holen('HAA_TRG_09', '009',
'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END HAA_TRG_09;
/