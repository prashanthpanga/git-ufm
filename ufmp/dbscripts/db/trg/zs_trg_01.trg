CREATE OR REPLACE TRIGGER zs_trg_01
 BEFORE DELETE  ON ZB_SUPPLIER
REFERENCING NEW AS NEW OLD AS OLD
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
:old.letz_aend_dat,
:old.aend_pers_nr,
:new.aend_pers_nr,
:new.letz_aend_dat,
:new.erst_pers_nr,  -- =null, wenn nicht vorhanden :new.erst_pers_nr
:new.erst_dat,      -- =null, wenn nicht vorhanden :new.erst_dat
l_aend_pers_nr_new,
l_letz_aend_dat_new,
l_erst_pers_nr_new,
l_erst_dat_new,
l_user,
l_cur_date);




/* Nur bei Update und Delete muss ein Journalsatz geschrieben werden */
IF  (deleting) THEN
/* Hier muss bei jedem Trigger der Tabellenname angepasst werden */
INSERT INTO ZB_SUPPLIER_jn
(
JN_OPERATION
,JN_ORACLE_USER
,JN_DATETIME
,JN_APPLN
,lief_nr
,supp_type
,erst_pers_nr
,erst_dat
,aend_pers_nr
,letz_aend_dat
,FILE_IDENTIFIER
,ws_kz)
VALUES
(
l_operation
,l_user
,l_cur_date
,'ZB'
,:old.lief_nr
,:old.supp_type
,:old.erst_pers_nr
,:old.erst_dat
,:old.aend_pers_nr
,:old.letz_aend_dat
,:old.FILE_IDENTIFIER
,:old.ws_kz);
END IF;
EXCEPTION WHEN OTHERS THEN
l_meldung :=
BD900K00.BD901P00_Meldung_holen('ZS_TRG_01', '009',
'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END ZS_TRG_01;
/
