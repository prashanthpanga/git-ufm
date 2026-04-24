-- Start of DDL Script for Trigger DBART.HAB_TRG_09
-- Generated 6/17/2015 6:28:54 PM from DBART@de_mcc_ew_151

CREATE OR REPLACE TRIGGER ZASM_TRG_01
 BEFORE   INSERT 
 ON zb_art_stock_movement 
REFERENCING NEW AS NEW OLD AS OLD
 FOR EACH ROW
DECLARE
l_meldung VARCHAR2(500);
BEGIN
INSERT INTO zb_art_stock_movement_arch(
 ID                             
,ZASM_OPERATION                  
,ZASM_ORACLE_USER                
,ZASM_DATETIME                   
,ZASM_APPLN                      
,ART_NR                         
,GEBI_NR                        
,VAR                            
,PROJEKTARTIKEL_XD_ID           
,SUBSYS_ART_NR                  
,PROJEKT_XD_ID                  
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
,LIEF_NR                        
,LAGER_LIEF_NR                  
,HIER_LFD                       
,BESTELL_MENGE                  
,EK_PREIS_EUR                   
,LIEFER_MENGE                   
,VERTEILTE_MENGE                
,ARTIKEL_STATUS                 
,DIST_TID                       
,SOLL_MENGE_1                   
,AKT_MENGE_1                    
,MARKT_BESTELL_POS_1            
,MARKT_BESTELL_NR_1    
,STATUS                         
,STATUS_EXPORT_STORE            
,STATUS_EXPORT_MDLS             
,WA_MENGE                      
,WA_BOX                           
,WE_MENGE
,WE_BOX
,MDLS_QTY
,MDLS_BOX_QTY

)
values 
(
 :new.ID                             
,:new.ZASM_OPERATION                  
,:new.ZASM_ORACLE_USER                
,:new.ZASM_DATETIME                   
,:new.ZASM_APPLN                      
,:new.ART_NR                         
,:new.GEBI_NR                        
,:new.VAR                            
,:new.PROJEKTARTIKEL_XD_ID           
,:new.SUBSYS_ART_NR                  
,:new.PROJEKT_XD_ID                  
,:new.EKSG_XD_ID                           
,:new.ERST_PERS_NR                   
,:new.ERST_DAT                       
,:new.AEND_PERS_NR                   
,:new.LETZ_AEND_DAT                  
,:new.ORDER_TID                      
,:new.BESTELL_NR                     
,:new.BESTELL_TYP                    
,:new.BESTELL_DAT                    
,:new.LIEFER_DAT                     
,:new.LIEF_NR                        
,:new.LAGER_LIEF_NR                  
,:new.HIER_LFD                       
,:new.BESTELL_MENGE                  
,:new.EK_PREIS_EUR                   
,:new.LIEFER_MENGE                   
,:new.VERTEILTE_MENGE                
,:new.ARTIKEL_STATUS                 
,:new.DIST_TID                       
,:new.SOLL_MENGE_1                   
,:new.AKT_MENGE_1                    
,:new.MARKT_BESTELL_POS_1            
,:new.MARKT_BESTELL_NR_1   
,:new.STATUS                         
,:new.STATUS_EXPORT_STORE            
,:new.STATUS_EXPORT_MDLS             
,:new.WA_MENGE                      
,:new.WA_BOX  
,:new.WE_MENGE
,:new.WE_BOX            
,:new.MDLS_QTY
,:new.MDLS_BOX_QTY
          
);


EXCEPTION WHEN OTHERS THEN
l_meldung :=
BD900K00.BD901P00_Meldung_holen('ZASM_TRG_01', '001',
'STDERR', 555, 0, 0, SQLERRM, NULL, NULL, NULL);
raise_application_error(-20001, l_meldung);
END ZASM_TRG_01;
/


-- End of DDL Script for Trigger DBART.HAB_TRG_09
