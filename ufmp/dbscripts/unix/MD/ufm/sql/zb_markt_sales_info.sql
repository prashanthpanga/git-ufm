SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_MARKT_SALES_INFO.SQL
 *   Autor:        K.Prem
 *   Version   :   1.0.000
 *   Parameter   : 1. Hier_LFD der VL        ( NULL=alle oder z.B. DE-MCC = 2711)
 *                 2. Bestelltag             ( NULL oder DD.MM.YYYY )
 *                 3. sales flag                 
 *                
 *
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     22.02.2017  Prem      Markt sales info
 * ==============================================================================
 */

DECLARE
  --
  l_hier_lfd_vl   NUMBER;
  l_trans_dat     DATE;
  l_sales_flag    NUMBER;
   --
  l_char          VARCHAR2(100);
  l_message       VARCHAR2(500); 
 
  -- get all HIER_LFD_VL
  --
  CURSOR  c_vl
  IS
          SELECT hier_lfd
            FROM ZB_VL
           WHERE kz_aktiv = 1
		   AND sub_in_hier_lfd is null
  ;
  --
BEGIN
   --
   -- Get Parameter HIER_LFD_VL
   --
   l_char := '&1';
   --
   IF  UPPER(l_char) = 'NULL'
   THEN
       l_hier_lfd_vl := NULL;
   ELSE
       l_hier_lfd_vl := &1;
   END IF;
   --
   -- Get Parameter TRANS_DAT
   --
   l_char := '&2';
   --
   IF  UPPER(l_char) = 'NULL'
   THEN
       l_trans_dat := trunc(sysdate);
   ELSE
       l_trans_dat := TO_DATE( l_char, 'DD.MM.YYYY' );
   END IF;
   --
   -- Get Parameter sales 
   --
   l_char := '&3';
   --
   IF  UPPER(l_char) = 'NULL'
   THEN
       l_sales_flag := NULL;
   ELSE
       l_sales_flag := &3;
   END IF;
     -- -----------------------------------------------------------------------
   -- Start  HIER_LFD_VL for manual parameter 
   -- -----------------------------------------------------------------------
   --
   IF  l_hier_lfd_vl IS NOT NULL
   THEN
       --
       -- Start markt sales for manual
     
      ZB400K01.get_markt_sales_info(l_hier_lfd_vl , l_trans_dat,l_sales_flag );
	  
      
       COMMIT;
    
   -- -----------------------------------------------------------------------
   -- Start  HIER_LFD_VL for auto run
   -- -----------------------------------------------------------------------
   --
   ELSE
       FOR r_in IN c_vl
       LOOP
           --
           -- Start markt sales for auto
           --
         ZB400K01.get_markt_sales_info( r_in.hier_lfd, l_trans_dat,l_sales_flag);
          
		  END LOOP;
           COMMIT;
        
     
   END IF;
   --
   begin 
   zb100k01.checkUFMStock;
   exception
   when others then 
    l_message := SQLERRM;
      DBMS_OUTPUT.PUT_LINE('ERROR : in checkUFMStock ' || l_message);
   end;
   
EXCEPTION 
  
   WHEN OTHERS THEN
      --
      l_message := SQLERRM;
      DBMS_OUTPUT.PUT_LINE('ERROR : ' || l_message);
      RAISE_APPLICATION_ERROR( -20001,'Message: ' || l_message );
      --
END;
/

EXIT
