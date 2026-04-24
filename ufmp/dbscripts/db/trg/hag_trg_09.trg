create or replace
TRIGGER HAG_TRG_09
 BEFORE DELETE OR INSERT OR UPDATE
 ON ZB_LAEGER
 FOR EACH ROW
DECLARE
  l_user VARCHAR2(200);
  l_operation VARCHAR2(3);
  l_meldung VARCHAR2(500);
  l_cur_date date;

  l_letz_aend_dat_new date;
  l_aend_pers_nr_new varchar2(200);
  l_erst_dat_new date;
  l_erst_pers_nr_new varchar2(200);
BEGIN
  if    updating then  l_operation := 'UPD';
  elsif deleting then  l_operation := 'DEL';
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

  -- SCHREIBEN HISTORY BEI UPDATE UND DELETE
  if (updating) or (deleting) then
  /* Hier muss bei jedem Trigger der Tabellenname angepasst werden */
      INSERT INTO ZB_LAEGER_JN
      (
        JN_OPERATION,
        JN_ORACLE_USER,
        JN_DATETIME,
        JN_APPLN,
  /* Jetzt kommen  die Datenfelder aus der Originaltabelle */
         LAGER_ID,
         LAGER_NAME,
         LIEF_NR,
        LAGER_ID_NR,
         LAGER_SID,
         ERST_PERS_NR,
         ERST_DAT,
         AEND_PERS_NR,
         LETZ_AEND_DAT,
         AGGRIGATE_EXP,
         CLOSE_ON_SAT,
         CLOSE_ON_SUN,
         CLOSE_ON_HOL,
	 STASBC0EQLBC2
      )
      VALUES
      (
         l_operation,
         l_user,
         l_cur_date,
  /* Achtung, richtiges Applikationskuerzel eintragen */
        'ZB',
  /* Jetzt kommen die Datenfelder aus der Originaltabelle */
        :old.LAGER_ID,
        :old.LAGER_NAME,
        :old.LIEF_NR,
        :old.LAGER_ID_NR,
        :old.LAGER_SID,
        :old.ERST_PERS_NR,
        :old.ERST_DAT,
        :old.AEND_PERS_NR,
        :old.LETZ_AEND_DAT,
        :old.AGGRIGATE_EXP,
        :old.CLOSE_ON_SAT,
        :old.CLOSE_ON_SUN,
        :old.CLOSE_ON_HOL,
	:old.STASBC0EQLBC2
      );
  end if;

EXCEPTION WHEN OTHERS THEN
l_meldung :=
C08K02.C08P11_GET_MSG           ('HAG_TRG_09', 9,     'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END HAG_TRG_09;
/