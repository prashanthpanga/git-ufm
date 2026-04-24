create or replace
TRIGGER H9C_TRG_09
 BEFORE DELETE OR INSERT OR UPDATE
 ON ZB_T_JOB_PLAN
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
INSERT INTO ZB_T_JOB_PLAN_JN
(
JN_OPERATION,
JN_ORACLE_USER,
JN_DATETIME,
JN_APPLN,
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
JOB_PLAN_ID,
JOB_DEFINITION_ID,
RUN_TIME,
RUN_ON_MON,
RUN_ON_TUE,
RUN_ON_WED,
RUN_ON_THU,
RUN_ON_FRI,
RUN_ON_SAT,
RUN_ON_SUN,
EMAIL_TO,
EMAIL_CC,
DATA_AS_ATTACHMENT,
FILENAME
)
VALUES
(
l_operation,
l_user,
l_cur_date,
/* Achtung, richtiges Applikationskuerzel eintragen */
'ZB',
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
:old.JOB_PLAN_ID,
:old.JOB_DEFINITION_ID,
:old.RUN_TIME,
:old.RUN_ON_MON,
:old.RUN_ON_TUE,
:old.RUN_ON_WED,
:old.RUN_ON_THU,
:old.RUN_ON_FRI,
:old.RUN_ON_SAT,
:old.RUN_ON_SUN,
:old.EMAIL_TO,
:old.EMAIL_CC,
:old.DATA_AS_ATTACHMENT,
:old.FILENAME
);
END IF;
EXCEPTION WHEN OTHERS THEN
l_meldung :=
BD900K00.BD901P00_Meldung_holen('H9C_TRG_09', '009',
'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END H9C_TRG_09;
/