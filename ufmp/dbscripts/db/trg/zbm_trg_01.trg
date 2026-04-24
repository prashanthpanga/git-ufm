
CREATE OR REPLACE TRIGGER zbm_trg_01
 BEFORE DELETE OR INSERT OR UPDATE
 ON zb_bkz_maintenance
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
  INSERT INTO zb_bkz_maintenance_jn
              (jn_operation, jn_oracle_user, jn_datetime, jn_appln, bkz_id,
               bkz, bkz_bez, hier_lfd, is_closed,
               aend_pers_nr, erst_dat, letz_aend_dat,
               gueltig_ab, gueltig_bis, exclude_store_exp
              )
       VALUES (l_operation, l_user, l_cur_date, 'ZB', :OLD.bkz_id,
               :OLD.bkz, :OLD.bkz_bez, :OLD.hier_lfd, :OLD.is_closed,
               :OLD.aend_pers_nr, :OLD.erst_dat, :OLD.letz_aend_dat,
               :OLD.gueltig_ab, :OLD.gueltig_bis, :OLD.exclude_store_exp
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
END zbm_trg_01;
/
