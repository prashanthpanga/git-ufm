PROMPT Creating trigger 'HCD_TRG_09'

-- Triggers for zb_auto_export

create or replace
TRIGGER HCD_TRG_09
 BEFORE INSERT OR DELETE OR UPDATE
 ON zb_auto_export
 REFERENCING NEW AS NEW OLD AS OLD
 FOR EACH ROW
DECLARE
 l_operation   VARCHAR2 (3);
 l_meldung     VARCHAR2 (32000);
 k_prio        zb001k01.t_meldungs_prio;
 k_mld_typ     zb001k01.t_meldungs_type;
 l_mld_typ     VARCHAR2 (200)           := 'HCD_TRG_09';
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

 BEGIN
  IF (UPDATING) OR (DELETING)
  THEN
   insert into zb_auto_export_jn
               (jn_operation, jn_datetime, autoexpflag, letz_aend_dat, autoexp_start_time, autoexp_interval_time
               )
        VALUES (l_operation, SYSDATE, :OLD.autoexpflag, :OLD.letz_aend_dat, :old.autoexp_start_time, :old.autoexp_interval_time
               );
  END IF;
 EXCEPTION
  WHEN OTHERS
  THEN
   l_meldung := ('ZB_AUTO_EXPORT => [' || :OLD.autoexpflag || ']');
   zb010k01.log_msg (l_mld_typ, l_meldung, k_prio.error);
 END;
EXCEPTION
 WHEN OTHERS
 then
  l_meldung := 
   bd900k00.bd901p00_meldung_holen ('HCD_TRG_09',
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
END HCD_TRG_09;
/