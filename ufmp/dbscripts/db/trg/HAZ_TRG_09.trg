PROMPT Creating trigger 'HAZ_TRG_09'

-- Triggers for ZB_EKSG_XD
--* 	Changes for 212000 
--* 	Temp commit for 212000 

create or replace
TRIGGER HAZ_TRG_09
 BEFORE DELETE OR INSERT OR UPDATE
 ON ZB_EKSG_XD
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
INSERT INTO ZB_EKSG_XD_JN
(
JN_OPERATION,
JN_ORACLE_USER,
JN_DATETIME,
JN_APPLN,
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
EKSG_XD_ID,
KZ_BKZ,
KZ_EK_PREIS_PFLEGE,
KZ_VK_PREIS_MARKT_PFLEGE,
KZ_MISCH_EK_PREIS_LAGER,
KZ_BEST_SCHEMA,
VORBEST_TAGE_VOR_PROJEKTSTART,
ZEITRAUM_KOPIE_PROD_ZUORD,
ERST_PERS_NR,
EKSG,
ERST_DAT,
AEND_PERS_NR,
LETZ_AEND_DAT,
KZ_AUTO_MENGEN_UEBERN,
HOLD_MDLS_EXP,
EMAIL_NAME,
SCREEN_EMAIL,         
SCREEN_FAX,
SCREEN_PDF,
AUTOEXP_EMAIL,
AUTOEXP_FAX,
AUTOEXP_PDF,
CONSIDER_ONLYGRE,
MDLS_PRICE,
PRICE_TYPE,
PT_STATUS,
DIST_KEY,
PERM_PREIS_KZ,
ARTEXCHANGE_SEARCH,
MAND_CODE,
SPT_DIST_KZ,
STORE_TOUR1,
STORE_TOUR2,
STORE_TOUR3,
STORE_TOUR4,
SQS_RELEASE,
CFA_TO_SG,
MAND_TYPE,
AUTO_ARTEXCHANGE_SEARCH,
DSD_SUPP_WHITELIST,
UPD_PRICE,
SQS_BOX_CAP,
STOC_FULLTEXT,
SHRINKAGE_PRICE_CORR_TYP,
SHRINKAGE_STOC_CORR_TYP
)
VALUES
(
l_operation,
l_user,
l_cur_date,
/* Achtung, richtiges Applikationskuerzel eintragen */
'ZB',
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
:old.EKSG_XD_ID,
:old.KZ_BKZ,
:old.KZ_EK_PREIS_PFLEGE,
:old.KZ_VK_PREIS_MARKT_PFLEGE,
:old.KZ_MISCH_EK_PREIS_LAGER,
:old.KZ_BEST_SCHEMA,
:old.VORBEST_TAGE_VOR_PROJEKTSTART,
:old.ZEITRAUM_KOPIE_PROD_ZUORD,
:old.ERST_PERS_NR,
:old.EKSG,
:old.ERST_DAT,
:old.AEND_PERS_NR,
:old.LETZ_AEND_DAT,
:old.KZ_AUTO_MENGEN_UEBERN,
:old.HOLD_MDLS_EXP,
:old.EMAIL_NAME,
:old.SCREEN_EMAIL,         
:old.SCREEN_FAX,
:old.SCREEN_PDF,
:old.AUTOEXP_EMAIL,
:old.AUTOEXP_FAX,
:old.AUTOEXP_PDF,
:old.CONSIDER_ONLYGRE,
:old.MDLS_PRICE,
:old.PRICE_TYPE,
:old.PT_STATUS,
:old.DIST_KEY,
:old.PERM_PREIS_KZ,
:old.ARTEXCHANGE_SEARCH,
:old.MAND_CODE,
:old.SPT_DIST_KZ,
:old.STORE_TOUR1,
:old.STORE_TOUR2,
:old.STORE_TOUR3,
:old.STORE_TOUR4,
:old.SQS_RELEASE,
:old.CFA_TO_SG,
:old.MAND_TYPE,
:old.AUTO_ARTEXCHANGE_SEARCH,
:old.DSD_SUPP_WHITELIST,
:old.UPD_PRICE,
:old.SQS_BOX_CAP,
:old.STOC_FULLTEXT,
:old.SHRINKAGE_PRICE_CORR_TYP,
:old.SHRINKAGE_STOC_CORR_TYP
);
END IF;
EXCEPTION WHEN OTHERS THEN
l_meldung :=
BD900K00.BD901P00_Meldung_holen('HAZ_TRG_09', '009',
'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END HAZ_TRG_09;
/