create or replace
TRIGGER HCJ_TRG_09
 BEFORE DELETE OR INSERT OR UPDATE
 ON ZB_PRE_ORDER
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
INSERT INTO ZB_PRE_ORDER_JN
(
JN_OPERATION,
JN_ORACLE_USER,
JN_DATETIME,
JN_APPLN,
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
PREORD_ID,
CURR_WEEK,
DEL_DAY_CALC_TYPE,
STORE_SALES_FROM,
STORE_SALES_TO,
STORE_CAPTURE_FROM,
STORE_CAPTURE_TO,
COT,
SALES_DESC,
STATUS,
EKSG_XD_ID,
ERST_PERS_NR,
ERST_DAT,
AEND_PERS_NR,
LETZ_AEND_DAT,
FIXED_DEL_DAYS,
STORE_DELDAYS,
DC_DELDAYS
)
VALUES
(
l_operation,
l_user,
l_cur_date,
/* Achtung, richtiges Applikationskuerzel eintragen */
'ZB',
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
:old.PREORD_ID,
:old.CURR_WEEK,
:old.DEL_DAY_CALC_TYPE,
:old.STORE_SALES_FROM,
:old.STORE_SALES_TO,
:old.STORE_CAPTURE_FROM,
:old.STORE_CAPTURE_TO,
:old.COT,
:old.SALES_DESC,
:old.STATUS,
:old.EKSG_XD_ID,
:old.ERST_PERS_NR,
:old.ERST_DAT,
:old.AEND_PERS_NR,
:old.LETZ_AEND_DAT,
:old.FIXED_DEL_DAYS,
:old.STORE_DELDAYS,
:old.DC_DELDAYS
);
END IF;
EXCEPTION WHEN OTHERS THEN
l_meldung :=
BD900K00.BD901P00_Meldung_holen('HCJ_TRG_09', '009',
'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END HCJ_TRG_09;
/