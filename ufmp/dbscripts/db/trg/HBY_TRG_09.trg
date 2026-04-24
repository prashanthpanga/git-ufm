PROMPT Creating trigger 'HBY_TRG_09'

-- Triggers for ZB_PROJEKTE_XD

create or replace
TRIGGER HBY_TRG_09
 BEFORE DELETE OR INSERT OR UPDATE
 ON ZB_PROJEKTE_XD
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
INSERT INTO ZB_PROJEKTE_XD_JN
(
JN_OPERATION,
JN_ORACLE_USER,
JN_DATETIME,
JN_APPLN,
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
PROJEKT_XD_ID,
PROJEKT_NAME,
STATUS,
ZEITR_VON,
ZEITR_BIS,
EINKAEUFER_ID,
KZ_FEIERTAG_PRUEFUNG,
EKSG_XD_ID,
ERST_PERS_NR,
ERST_DAT,
AEND_PERS_NR,
LETZ_AEND_DAT,
KZ_SORTIMENT_TYP,
IS_SPLIT_ALLOWED,
PORT1,   
PORT2,
IS_AUTO_EXP_ALLOWED,
AUTOEXP_PORT1_STATUS,
AUTOEXP_PORT2_STATUS,
COT1,
COT2,
MOQPERCENTAGE,
SQSBOXES,      
SQSDMS,
SQSSB,
PUSH_THROUGH,
WS_EXPORT
)
VALUES
(
l_operation,
l_user,
l_cur_date,
/* Achtung, richtiges Applikationskuerzel eintragen */
'ZB',
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
:old.PROJEKT_XD_ID,
:old.PROJEKT_NAME,
:old.STATUS,
:old.ZEITR_VON,
:old.ZEITR_BIS,
:old.EINKAEUFER_ID,
:old.KZ_FEIERTAG_PRUEFUNG,
:old.EKSG_XD_ID,
:old.ERST_PERS_NR,
:old.ERST_DAT,
:old.AEND_PERS_NR,
:old.LETZ_AEND_DAT,
:old.KZ_SORTIMENT_TYP,
:old.IS_SPLIT_ALLOWED,
:old.PORT1,   
:old.PORT2,
:old.IS_AUTO_EXP_ALLOWED,
:old.AUTOEXP_PORT1_STATUS,
:old.AUTOEXP_PORT2_STATUS,
:old.COT1,
:old.COT2,
:old.MOQPERCENTAGE,
:old.SQSBOXES,      
:old.SQSDMS,
:old.SQSSB,
:old.PUSH_THROUGH,
:old.WS_EXPORT
);
END IF;
EXCEPTION WHEN OTHERS THEN
l_meldung :=
BD900K00.BD901P00_Meldung_holen('HBY_TRG_09', '009',
'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END HBY_TRG_09;
/