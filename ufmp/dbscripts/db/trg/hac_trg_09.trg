PROMPT Creating trigger 'HAC_TRG_09'

-- Triggers for zb_lief_bestellung

create or replace
TRIGGER hac_trg_09
 BEFORE
  INSERT OR DELETE OR UPDATE
 ON zb_lief_bestellung
REFERENCING NEW AS NEW OLD AS OLD
 FOR EACH ROW
--* 	Changes for 212000 
--* 	Temp commit for 212000 
DECLARE
l_user VARCHAR2(20);
l_operation VARCHAR2(3);
l_meldung VARCHAR2(500);
l_cur_date date;

l_letz_aend_dat_new date;
l_aend_pers_nr_new varchar2(12);
l_erst_dat_new date;
l_erst_pers_nr_new varchar2(12);

l_bestell_typ VARCHAR2(10) default null;
l_trans_type   VARCHAR2(10) default null;
l_aend_pers_nr varchar2(12) default null; 
l_pers_nr_sperr varchar2(12) default null; 


l_del_date   zb_bestellung.liefer_dat%type;
l_ord_date   zb_bestellung.bestell_dat%type;
l_dc         zb_bestellung.lager_lief_nr%type; 
l_supp       zb_bestellung.lief_nr%type; 
l_projId     zb_bestellung.projekt_xd_id%type; 
l_tid        zb_bestellung.tid%type; 
l_eksg_xd_id        zb_bestellung.eksg_xd_id%type; 

C_STOC_ORD_TYPE VARCHAR2(30)  DEFAULT 'STOC';

C_MDLS_PHY_TYPE VARCHAR2(30)  DEFAULT 'MDLS_PHY';
C_MDLS_WE_TYPE VARCHAR2(30)  DEFAULT  'MDLS-WE';
C_MDLS_BV_TYPE VARCHAR2(30)  DEFAULT 'MDLS_BV';
C_UI_BV_TYPE VARCHAR2(30)  DEFAULT 'UI_BV';

l_mdls_qty      zb_art_stock_movement.mdls_qty%type;
l_mdls_box_qty  zb_art_stock_movement.mdls_box_qty%type;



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


if (deleting) then
l_bestell_typ    := :old.BESTELL_TYP;
l_tid            := :old.TID;
else 
l_bestell_typ    := :new.BESTELL_TYP;
l_tid            := :new.TID;
end if ;



l_aend_pers_nr   := :new.AEND_PERS_NR;
l_pers_nr_sperr   := :new.pers_nr_sperr;--  to handle UI stock correction

if(  l_aend_pers_nr =C_MDLS_PHY_TYPE or l_aend_pers_nr= C_MDLS_WE_TYPE or l_aend_pers_nr= C_MDLS_BV_TYPE or l_pers_nr_sperr= C_UI_BV_TYPE ) then
if (l_pers_nr_sperr= C_UI_BV_TYPE) then 
     l_trans_type   :=  l_pers_nr_sperr;
else l_trans_type   :=  l_aend_pers_nr; 
end if;

l_mdls_qty     :=  nvl(:new.liefer_menge,0) - nvl(:old.liefer_menge,0) ;
l_mdls_box_qty :=  nvl(:new.we_box,0) - nvl(:old.we_box,0) ;

else 
l_trans_type   :=  l_bestell_typ;
end if ;



/*
if (inserting) or (updating) then
:new.aend_pers_nr  := l_aend_pers_nr_new;
:new.letz_aend_dat := l_letz_aend_dat_new;
:new.erst_pers_nr  := l_erst_pers_nr_new; --auskomment. wenn nicht vorh.
:new.erst_dat      := l_erst_dat_new ;    --auskomment. wenn nicht vorh.
end if;
*/
/* find the purchage order type */
    begin
    select  o.bestell_dat,o.liefer_dat ,o.lager_lief_nr,o.lief_nr,o.projekt_xd_id,o.eksg_xd_id
    into     l_ord_date  ,l_del_date  ,l_dc           ,l_supp,l_projId,l_eksg_xd_id
    from zb_bestellung o
    where 1=1 
    and o.tid= l_tid;
    exception
    when others then
    null;
    end;



IF  (  (l_bestell_typ = C_STOC_ORD_TYPE) and ( (inserting) or (updating) ) )  THEN

INSERT INTO zb_art_stock_movement(
 ID
 ,ZASM_OPERATION
,ZASM_ORACLE_USER
,ZASM_DATETIME
,ZASM_APPLN
, ART_NR   
,VAR   
,GEBI_NR  
,PROJEKTARTIKEL_XD_ID 
,SUBSYS_ART_NR   
,EKSG_XD_ID

,ERST_PERS_NR
,ERST_DAT    
,AEND_PERS_NR 
,LETZ_AEND_DAT

,ORDER_TID 
,BESTELL_NR 
,BESTELL_TYP

,BESTELL_DAT
,LIEFER_DAT
,LAGER_LIEF_NR
,LIEF_NR
,PROJEKT_XD_ID

,BESTELL_MENGE
,EK_PREIS_EUR 
,LIEFER_MENGE 
,VERTEILTE_MENGE 
,ARTIKEL_STATUS
,WE_MENGE                      
,WE_BOX                        
,MDLS_QTY
,MDLS_BOX_QTY

)
values 
(
zb_art_stock_movement_SEQ.nextval,

l_operation,
l_user,
l_cur_date,
/* Achtung, richtiges Applikationskuerzel eintragen */
'ZB',

:new.ART_NR,
:new.VAR,
:new.GEBI_NR,
:new.PROJEKTARTIKEL_XD_ID,
:new.SUBSYS_ART_NR ,
l_eksg_xd_id,

:new.ERST_PERS_NR,
:new.ERST_DAT,
:new.AEND_PERS_NR,
:new.LETZ_AEND_DAT,

:new.TID,
:new.BESTELL_NR,
l_trans_type,
l_ord_date,
l_del_date,
l_dc,
l_supp,
l_projId,

:new.BESTELL_MENGE,
:new.EK_PREIS_EUR,
:new.LIEFER_MENGE,
:new.VERTEILTE_MENGE,
:new.ARTIKEL_STATUS,
:new.WE_MENGE,                      
:new.WE_BOX ,
l_mdls_qty,
l_mdls_box_qty
);

end if;


IF  (  (l_bestell_typ = C_STOC_ORD_TYPE ) and  (deleting)  ) THEN

INSERT INTO zb_art_stock_movement(
 ID
,ZASM_OPERATION
,ZASM_ORACLE_USER
,ZASM_DATETIME
,ZASM_APPLN
 
,ART_NR   
,VAR   
,GEBI_NR  
,PROJEKTARTIKEL_XD_ID 
,SUBSYS_ART_NR   
,EKSG_XD_ID

,ERST_PERS_NR
,ERST_DAT    
,AEND_PERS_NR 
,LETZ_AEND_DAT

,ORDER_TID 
,BESTELL_NR 
,BESTELL_TYP

,BESTELL_DAT
,LIEFER_DAT
,LAGER_LIEF_NR
,LIEF_NR
,PROJEKT_XD_ID

,BESTELL_MENGE
,EK_PREIS_EUR 
,LIEFER_MENGE 
,VERTEILTE_MENGE 
,ARTIKEL_STATUS
,WE_MENGE                      
,WE_BOX  
)
values 
(
zb_art_stock_movement_SEQ.nextval,

l_operation,
l_user,
l_cur_date,
/* Achtung, richtiges Applikationskuerzel eintragen */
'ZB',

:old.ART_NR,
:old.VAR,
:old.GEBI_NR,
:old.PROJEKTARTIKEL_XD_ID,
:old.SUBSYS_ART_NR ,
l_eksg_xd_id,

:old.ERST_PERS_NR,
:old.ERST_DAT,
:old.AEND_PERS_NR,
:old.LETZ_AEND_DAT,

:old.TID,
:old.BESTELL_NR,
:old.BESTELL_TYP,

l_ord_date,
l_del_date,
l_dc,
l_supp,
l_projId,

:old.BESTELL_MENGE,
:old.EK_PREIS_EUR,
:old.LIEFER_MENGE,
:old.VERTEILTE_MENGE,
:old.ARTIKEL_STATUS,
:old.WE_MENGE,
:old.WE_BOX  
);

end if;

/* Nur bei Update und Delete muss ein Journalsatz geschrieben werden */
IF (updating) OR (deleting) THEN
/* Hier muss bei jedem Trigger der Tabellenname angepasst werden */
INSERT INTO ZB_LIEF_BESTELLUNG_JN
(
JN_OPERATION,
JN_ORACLE_USER,
JN_DATETIME,
JN_APPLN,
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
TID,
BESTELL_NR,
BESTELL_TYP,
ART_NR,
VAR,
GEBI_NR,
SUBSYS_ART_NR,
SOLL_MENGE,
BESTELL_MENGE,
EK_PREIS_EUR,
EK_PREIS_UKZ,
EK_PREIS,
LIEFER_MENGE,
ERST_PERS_NR,
ERST_DAT,
AEND_PERS_NR,
LETZ_AEND_DAT,
VERTEILTE_MENGE,
ARTIKEL_STATUS,
PERS_NR_SPERR,
BESTELL_MENGE_LETZT,
EK_PREIS_EUR_LETZT,
VORBEST_XD_ID,
VORBEST_ART_XD_ID,
PROJEKTARTIKEL_XD_ID,
MARKT_BEST_LIEF_XD_ID,
MARKT_BESTELL_ART_XD_ID,
MARKT_BEST_LIEF_ART_XD_ID,
MARKT_BESTELL_ART_LIEF_XD_ID,
BESTELLUNG_XD_ID,
WE_MENGE,
WE_BOX,
MRP,
STSTZ,
EK_MWST,
HSN,        
CGST,      
SGST,      
CESS,    
IGST,
VK_SKU_GEBI_NR
)
VALUES
(
l_operation,
l_user,
l_cur_date,
/* Achtung, richtiges Applikationskuerzel eintragen */
'ZB',
/* Jetzt kommen die Datenfelder aus der Originaltabelle */
:old.TID,
:old.BESTELL_NR,
:old.BESTELL_TYP,
:old.ART_NR,
:old.VAR,
:old.GEBI_NR,
:old.SUBSYS_ART_NR,
:old.SOLL_MENGE,
:old.BESTELL_MENGE,
:old.EK_PREIS_EUR,
:old.EK_PREIS_UKZ,
:old.EK_PREIS,
:old.LIEFER_MENGE,
:old.ERST_PERS_NR,
:old.ERST_DAT,
:old.AEND_PERS_NR,
:old.LETZ_AEND_DAT,
:old.VERTEILTE_MENGE,
:old.ARTIKEL_STATUS,
:old.PERS_NR_SPERR,
:old.BESTELL_MENGE_LETZT,
:old.EK_PREIS_EUR_LETZT,
:old.VORBEST_XD_ID,
:old.VORBEST_ART_XD_ID,
:old.PROJEKTARTIKEL_XD_ID,
:old.MARKT_BEST_LIEF_XD_ID,
:old.MARKT_BESTELL_ART_XD_ID,
:old.MARKT_BEST_LIEF_ART_XD_ID,
:old.MARKT_BESTELL_ART_LIEF_XD_ID,
:old.BESTELLUNG_XD_ID,
:old.WE_MENGE,
:old.WE_BOX,
:old.MRP,
:OLD.STSTZ,
:OLD.EK_MWST,
:OLD.HSN,        
:OLD.CGST,      
:OLD.SGST,      
:OLD.CESS,    
:OLD.IGST,
:OLD.VK_SKU_GEBI_NR
);
END IF;
EXCEPTION WHEN OTHERS THEN
l_meldung :=
BD900K00.BD901P00_Meldung_holen('HAC_TRG_09', '009',
'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END HAC_TRG_09;
/