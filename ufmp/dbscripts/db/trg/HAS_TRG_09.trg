create or replace
TRIGGER HAS_TRG_09
 BEFORE DELETE OR INSERT OR UPDATE
 ON ZB_BEST_SCHEMA_HIER_LIEF_WO_XD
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
INSERT INTO ZB_BEST_SCHEMA_HIER_L_WO_XD_JN
(
JN_OPERATION,
JN_ORACLE_USER,
JN_DATETIME,
JN_APPLN,
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
BEST_SCHEMA_HIER_LIEF_WO_XD_ID,
LIEFERZEIT1,
LIEFERZEIT2,
KZ_BESTELLTAG_MO,
KZ_BESTELLTAG_DI,
KZ_BESTELLTAG_MI,
KZ_BESTELLTAG_DO,
KZ_BESTELLTAG_FR,
KZ_BESTELLTAG_SA,
KZ_BESTELLTAG_SO,
KZ_ZWEITE_LIEF_MO,
KZ_ZWEITE_LIEF_DI,
KZ_ZWEITE_LIEF_MI,
KZ_ZWEITE_LIEF_DO,
KZ_ZWEITE_LIEF_FR,
KZ_ZWEITE_LIEF_SA,
KZ_ZWEITE_LIEF_SO,
HIER_LFD,
BEST_SCHEMA_XD_ID,
LIEFERZEIT1_MO,
LIEFERZEIT1_DI,
LIEFERZEIT1_MI,
LIEFERZEIT1_DO,
LIEFERZEIT1_FR,
LIEFERZEIT1_SA,
LIEFERZEIT1_SO,
LIEFERZEIT2_MO,
LIEFERZEIT2_DI,
LIEFERZEIT2_MI,
LIEFERZEIT2_DO,
LIEFERZEIT2_FR,
LIEFERZEIT2_SA,
LIEFERZEIT2_SO,
ERST_PERS_NR,
ERST_DAT,
AEND_PERS_NR,
LETZ_AEND_DAT,
EXPORT_KZ
)
VALUES
(
l_operation,
l_user,
l_cur_date,
/* Achtung, richtiges Applikationskuerzel eintragen */
'ZB',
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
:old.BEST_SCHEMA_HIER_LIEF_WO_XD_ID,
:old.LIEFERZEIT1,
:old.LIEFERZEIT2,
:old.KZ_BESTELLTAG_MO,
:old.KZ_BESTELLTAG_DI,
:old.KZ_BESTELLTAG_MI,
:old.KZ_BESTELLTAG_DO,
:old.KZ_BESTELLTAG_FR,
:old.KZ_BESTELLTAG_SA,
:old.KZ_BESTELLTAG_SO,
:old.KZ_ZWEITE_LIEF_MO,
:old.KZ_ZWEITE_LIEF_DI,
:old.KZ_ZWEITE_LIEF_MI,
:old.KZ_ZWEITE_LIEF_DO,
:old.KZ_ZWEITE_LIEF_FR,
:old.KZ_ZWEITE_LIEF_SA,
:old.KZ_ZWEITE_LIEF_SO,
:old.HIER_LFD,
:old.BEST_SCHEMA_XD_ID,
:old.LIEFERZEIT1_MO,
:old.LIEFERZEIT1_DI,
:old.LIEFERZEIT1_MI,
:old.LIEFERZEIT1_DO,
:old.LIEFERZEIT1_FR,
:old.LIEFERZEIT1_SA,
:old.LIEFERZEIT1_SO,
:old.LIEFERZEIT2_MO,
:old.LIEFERZEIT2_DI,
:old.LIEFERZEIT2_MI,
:old.LIEFERZEIT2_DO,
:old.LIEFERZEIT2_FR,
:old.LIEFERZEIT2_SA,
:old.LIEFERZEIT2_SO,
:old.ERST_PERS_NR,
:old.ERST_DAT,
:old.AEND_PERS_NR,
:old.LETZ_AEND_DAT,
:old.EXPORT_KZ
);
END IF;
EXCEPTION WHEN OTHERS THEN
l_meldung :=
BD900K00.BD901P00_Meldung_holen('HAS_TRG_09', '009',
'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END HAS_TRG_09;
/