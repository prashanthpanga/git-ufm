CREATE OR REPLACE 
FUNCTION  na_art_header_data ( pi_art_nr             VARCHAR2
                            , pi_art_nr_op          VARCHAR2
                            , pi_art_bez_altern     VARCHAR2 DEFAULT NULL
                            , pi_art_bez_altern_op  VARCHAR2 DEFAULT NULL
                            )
RETURN   na_art_header_tab PIPELINED 
IS
  STMT0        VARCHAR2(2000) 
  :='SELECT ''WWS'''                                    ||CHR(10)||
    ',      MD5.ART_NR'                                 ||CHR(10)||
    ',      MAA.LOESCH_DAT'                             ||CHR(10)||
    ',      MD5.ART_BEZ_ALTERN'                         ||CHR(10)||
    ',      MD5.GUELTIG_AB'                             ||CHR(10)||
    ',      MD5.GUELTIG_BIS'                            ||CHR(10)||
    ',      MD5.ML_GUELTIG_AB'                          ||CHR(10)||
    ',      MD5.ML_GUELTIG_BIS'                         ||CHR(10)||
    ',      MD5.BEMERK'                                 ||CHR(10)||
    ',      MD5.HERST_KURZ_BEZ'                         ||CHR(10)||
    ',      MD5.RE_TEXT'                                ||CHR(10)||
    ',      MD5.REK_WGM_BEREICH'                        ||CHR(10)||
    ',      MD5.U15_KZ_FNF'                             ||CHR(10)||
    ',      MD5.U15_WWS_WG'                             ||CHR(10)||
    ',      MD5.SPRACH_KZ'                              ||CHR(10)||
    ',      NULL ART_BEZ'                               ||CHR(10)||
    ',      NULL MAJ_GUELTIG_AB'                        ||CHR(10)||
    ',      NULL MAJ_GUELTIG_BIS'                       ||CHR(10)||
    ',      NULL ML_MAJ_GUELTIG_AB'                     ||CHR(10)||
    ',      NULL ML_MAJ_GUELTIG_BIS'                    ||CHR(10)||
    ',      NULL ART_ZUSFUE_KZ'                         ||CHR(10)||
    ',      NULL EK_MWST_AUSN'                          ||CHR(10)||
    ',      NULL WG'                                    ||CHR(10)||
    ',      NULL WHG'                                   ||CHR(10)||
    ',      NULL WUG'                                   ||CHR(10)||
    ',      NULL UMU_ARTIKEL_ART'                       ||CHR(10)||
    ',      NULL UR1_MWST'                              ||CHR(10)||
    ',      NULL EKSG'                                  ||CHR(10)||
    ',      NULL VAR_AUFL_KZ'                           ||CHR(10)||
    ',      NULL VK_MWST_AUSN'                          ||CHR(10)||
    ',      NULL LETZ_AEND_DAT'                         ||CHR(10)||
    ',      NULL AEND_PERS_NR'                          ||CHR(10)||
    ',      NULL WUG_BEZ'                               ||CHR(10)||
    ',      NULL RM4_GUELTIG_AB'                        ||CHR(10)||
    ',      NULL RM4_GUELTIG_BIS'                       ||CHR(10)||
    ',      NULL WWS_WG_LNG1'                           ||CHR(10)||
    ',      NULL WWS_WG_LNG2'                           ||CHR(10)||
    ',      NULL WWS_WG_LNG3'                           ||CHR(10)||
    ',      NULL R15_GUELTIG_AB'                        ||CHR(10)||
    ',      NULL R15_GUELTIG_BIS'                       ||CHR(10)||
    ',      NULL EAQ_GUELTIG_AB'                        ||CHR(10)||
    ',      NULL EAQ_GUELTIG_BIS'                       ||CHR(10)||
    ',      NULL PWG'                                   ||CHR(10)||
    ',      NULL U15_WG_3'                              ||CHR(10)||
    ',      NULL PWUG'                                  ||CHR(10)||
--  ',      NULL PWUG_BEZ'                              ||CHR(10)||
    ',      NULL R7A_GUELTIG_AB'                        ||CHR(10)||
    ',      NULL R7A_GUELTIG_BIS'                       ||CHR(10)||
--  ',      NULL WGM_BEREICH_BEZ'                       ||CHR(10)||
    ',      NULL N9H_GUELTIG_AB'                        ||CHR(10)||
    ',      NULL N9H_GUELTIG_BIS'                       ||CHR(10)||
    ',      NULL N9J_GUELTIG_AB'                        ||CHR(10)||
    ',      NULL N9J_GUELTIG_BIS'                       ||CHR(10)
  ;
  WHRE0        VARCHAR2(2000) :=
    'FROM   MA_ARTIKEL                              MAA'||CHR(10)||
    ',      MA_NWW_WW_DAT_ML_J_VIEW                 MD5'||CHR(10)||
    'WHERE  MD5.ART_NR = MAA.ART_NR'                    ||CHR(10)||
    'AND    MAA.LOESCH_DAT IS NULL'                     ||CHR(10)
  ;
  ORDBY        VARCHAR2(2000) :=
    'ORDER BY ART_NR'                                   ||CHR(10)||
    ',     GUELTIG_AB'
  ;
  
  TYPE         ref0 IS REF CURSOR;
  cur0         ref0;

  out_rec      na_art_header_rec := na_art_header_rec('','','','','','','','','','','','','',''
                                    ,'','','','','','','','','','','','','',''
                                    ,'','','','','','','','','','','','','',''
                                    ,'','','','','','','','',''
                                    );
BEGIN
  IF   pi_art_nr IS NOT NULL
  THEN WHRE0 := WHRE0||'AND    MD5.ART_NR '||pi_art_nr_op||' '''||pi_art_nr||''''||CHR(10);
  END  IF;

  IF   pi_art_bez_altern IS NOT NULL
  THEN WHRE0 := WHRE0||'AND    MD5.ART_BEZ_ALTERN '||pi_art_bez_altern_op||' '''||pi_art_bez_altern||''''||CHR(10);
  END  IF;
  DBMS_OUTPUT.Enable(1000000);
  DBMS_OUTPUT.Put_Line(SUBSTR(STMT0,001,250));
  DBMS_OUTPUT.Put_Line(SUBSTR(STMT0,251,250));
  DBMS_OUTPUT.Put_Line(WHRE0);
  DBMS_OUTPUT.Put_Line(ORDBY);
  OPEN cur0 FOR STMT0||WHRE0||ORDBY;
  LOOP
    FETCH cur0 INTO  out_rec.WWS
                    ,out_rec.ART_NR                         
                    ,out_rec.LOESCH_DAT                     
                    ,out_rec.ART_BEZ_ALTERN
                    ,out_rec.GUELTIG_AB                     
                    ,out_rec.GUELTIG_BIS                    
                    ,out_rec.ML_MD5_GUELTIG_AB              
                    ,out_rec.ML_MD5_GUELTIG_BIS             
                    ,out_rec.BEMERK                         
                    ,out_rec.HERST_KURZ_BEZ                 
                    ,out_rec.RE_TEXT                        
                    ,out_rec.REK_WGM_BEREICH                
                    ,out_rec.U15_KZ_FNF                     
                    ,out_rec.U15_WWS_WG                     
                    ,out_rec.SPRACH_KZ
                    ,out_rec.ART_BEZ                        
                    ,out_rec.MAJ_GUELTIG_AB                 
                    ,out_rec.MAJ_GUELTIG_BIS                
                    ,out_rec.ML_MAJ_GUELTIG_AB              
                    ,out_rec.ML_MAJ_GUELTIG_BIS
                    ,out_rec.ART_ZUSFUE_KZ                  
                    ,out_rec.EK_MWST_AUSN                   
                    ,out_rec.WG                             
                    ,out_rec.WHG                            
                    ,out_rec.WUG                            
                    ,out_rec.UMU_ARTIKEL_ART                
                    ,out_rec.UR1_MWST                       
                    ,out_rec.EKSG                           
                    ,out_rec.VAR_AUFL_KZ                    
                    ,out_rec.VK_MWST_AUSN                   
                    ,out_rec.LETZ_AEND_DAT                  
                    ,out_rec.AEND_PERS_NR                   
                    ,out_rec.WUG_BEZ                        
                    ,out_rec.RM4_GUELTIG_AB                 
                    ,out_rec.RM4_GUELTIG_BIS                
                    ,out_rec.WWS_WG_LNG1                    
                    ,out_rec.WWS_WG_LNG2                    
                    ,out_rec.WWS_WG_LNG3                    
                    ,out_rec.R15_GUELTIG_AB                 
                    ,out_rec.R15_GUELTIG_BIS                
                    ,out_rec.EAQ_GUELTIG_AB                 
                    ,out_rec.EAQ_GUELTIG_BIS                
                    ,out_rec.PWG                            
                    ,out_rec.U15_WG_3                       
                    ,out_rec.PWUG                           
--                    ,out_rec.PWUG_BEZ                       
                    ,out_rec.R7A_GUELTIG_AB                 
                    ,out_rec.R7A_GUELTIG_BIS                
--                    ,out_rec.WGM_BEREICH_BEZ                
                    ,out_rec.N9H_GUELTIG_AB                 
                    ,out_rec.N9H_GUELTIG_BIS                
                    ,out_rec.N9J_GUELTIG_AB                 
                    ,out_rec.N9J_GUELTIG_BIS    
    ;
    EXIT WHEN cur0%NOTFOUND;
    PIPE ROW(out_rec);
--    DBMS_OUTPUT.Put_Line( out_rec.WWS );
  END LOOP;
  CLOSE cur0;
  RETURN;
END;
/
