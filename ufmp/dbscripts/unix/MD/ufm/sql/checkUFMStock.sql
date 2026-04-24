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
 *   #1     12.05.2023  Prem     ufm and mdls stock adjustment.
 * ==============================================================================
 */

DECLARE

  l_message       VARCHAR2(500); 

   BEGIN 
   zb100k01.checkUFMStock;
   exception
   when others then 
    l_message := SQLERRM;
      DBMS_OUTPUT.PUT_LINE('ERROR : in checkUFMStock ' || l_message);

END;
/

EXIT