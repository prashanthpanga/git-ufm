create or replace
TRIGGER HCL_TRG_09
 BEFORE DELETE OR INSERT OR UPDATE
 ON ZB_PRE_ORDER_AVG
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
INSERT INTO ZB_PRE_ORDER_AVG_JN
(
JN_OPERATION,
JN_ORACLE_USER,
JN_DATETIME,
JN_APPLN,
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
PREORD_AVG_ID,
PREORD_ID,
ART_NR,
VAR,
EK_GEBI_NR,
VK_GEBI_NR,
PROJEKTARTIKEL_XD_ID,
PROJEKT_XD_ID,
STORE_GRP_ID,
SPECIAL_PRICE,
BUYING_PRICE,
COMMENTS,
TARGET_QTY,
ERST_PERS_NR,
ERST_DAT,
AEND_PERS_NR,
LETZ_AEND_DAT,
STORE_LIST,
PREFERRED_LIEF_NR,
PROJ_TYP,
MAX_LIMIT
)
VALUES
(
l_operation,
l_user,
l_cur_date,
/* Achtung, richtiges Applikationskuerzel eintragen */
'ZB',
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
:old.PREORD_AVG_ID,
:old.PREORD_ID,
:old.ART_NR,
:old.VAR,
:old.EK_GEBI_NR,
:old.VK_GEBI_NR,
:old.PROJEKTARTIKEL_XD_ID,
:old.PROJEKT_XD_ID,
:old.STORE_GRP_ID,
:old.SPECIAL_PRICE,
:old.BUYING_PRICE,
:old.COMMENTS,
:old.TARGET_QTY,
:old.ERST_PERS_NR,
:old.ERST_DAT,
:old.AEND_PERS_NR,
:old.LETZ_AEND_DAT,
:old.STORE_LIST,
:old.PREFERRED_LIEF_NR,
:old.PROJ_TYP,
:old.MAX_LIMIT
);
END IF;
EXCEPTION WHEN OTHERS THEN
l_meldung :=
BD900K00.BD901P00_Meldung_holen('HCL_TRG_09', '009',
'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END HCL_TRG_09;
/