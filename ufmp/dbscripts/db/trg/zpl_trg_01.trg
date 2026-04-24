
CREATE OR REPLACE TRIGGER zpl_trg_01
 BEFORE DELETE OR INSERT OR UPDATE
 ON ZB_T_PAXD_LIEFERANTEN_XD
 REFERENCING NEW AS NEW OLD AS OLD
 FOR EACH ROW
DECLARE
 l_user                VARCHAR2 (20);
 l_operation           VARCHAR2 (3);
 l_meldung             VARCHAR2 (500);
 l_cur_date            DATE;
 l_letz_aend_dat_new   DATE;
 l_aend_pers_nr_new    VARCHAR2 (12);
 l_erst_dat_new        DATE;
 l_erst_pers_nr_new    VARCHAR2 (12);
BEGIN
 IF (UPDATING)
 THEN
  l_operation := 'UPD';
 ELSIF (DELETING)
 THEN
  l_operation := 'DEL';
 ELSE
  l_operation := 'INS';
 END IF;

-- BESTIMMEN REVISIONSINFORMATIONEN
 rt900p00 (l_operation,
           :OLD.letz_aend_dat,
           :OLD.aend_pers_nr,
           :NEW.aend_pers_nr,
           :NEW.letz_aend_dat,
           NULL,              -- =null, wenn nicht vorhanden :new.erst_pers_nr
           :NEW.erst_dat,         -- =null, wenn nicht vorhanden :new.erst_dat
           l_aend_pers_nr_new,
           l_letz_aend_dat_new,
           l_erst_pers_nr_new,
           l_erst_dat_new,
           l_user,
           l_cur_date
          );

 IF (INSERTING) OR (UPDATING)
 THEN
  :NEW.aend_pers_nr := l_aend_pers_nr_new;
  :NEW.letz_aend_dat := l_letz_aend_dat_new;
--:new.erst_pers_nr  := l_erst_pers_nr_new; --auskomment. wenn nicht vorh.
  :NEW.erst_dat := l_erst_dat_new;             --auskomment. wenn nicht vorh.
 END IF;

/* Nur bei Update und Delete muss ein Journalsatz geschrieben werden */
 IF (UPDATING) OR (DELETING)
 THEN
/* Hier muss bei jedem Trigger der Tabellenname angepasst werden */
  INSERT INTO ZB_T_PAXD_LIEFERANTEN_XD_JN
              (jn_operation, jn_oracle_user, jn_datetime, jn_appln, LIEF_NR,
               ERST_PERS_NR, ERST_DAT, AEND_PERS_NR, LETZ_AEND_DAT
              )
       VALUES (l_operation, l_user, l_cur_date, 'ZB', :OLD.LIEF_NR,
               :OLD.ERST_PERS_NR, :OLD.ERST_DAT, :OLD.AEND_PERS_NR, :OLD.LETZ_AEND_DAT
              );
 END IF;
EXCEPTION
 WHEN OTHERS
 THEN
  l_meldung :=
   bd900k00.bd901p00_meldung_holen ('zbm_trg_01',
                                    '009',
                                    'STDERR',
                                    555,
                                    0,
                                    0,
                                    SQLERRM,
                                    NULL,
                                    NULL,
                                    NULL
                                   );
  raise_application_error (-20001, l_meldung);
END zpl_trg_01;
/
