SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_RESEND_ORDER_SCHEME.SQL
 *   Autor:        H. Kalk (Comet-Software-Beratung)
 *   Version   :   1.0.000
 *   Aufgabe:      resend of order scheme informations 
 *
 *   Parameter   : Stichtag in der Form DD.MM.YYYY (String)
 * 				   Store Hier_lfd z.B.: 7001		
 *
 *   Ausgabewert : keine
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     09.03.2009  HKa     Erstellt
 *   #2     16.11.2012  MFr     switched call to zb100k01.os_resend which controls 
 *                              if only a certain store shall be exported or several
 * ==============================================================================
 */
DECLARE
  --
  l_message       VARCHAR2(2000);
  --
  pi_stichtag   			VARCHAR2(100):= '&1';
  pi_store_hier_lfd   VARCHAR2(100):= '&2';
  l_stichtag      DATE;
  l_vl			  NUMBER;
  l_store_hier_lfd NUMBER;	
  --
  e_RC            EXCEPTION;
  --
BEGIN
	 
	 
	 IF (pi_stichtag IS NULL) OR (pi_stichtag = 'NULL') THEN
	 	 l_stichtag := NULL;
	 ELSE
	   l_stichtag := trunc( to_date(pi_stichtag, 'DD.MM.YYYY') );
   END IF;
   
   IF (pi_store_hier_lfd IS NULL) OR (pi_store_hier_lfd = 'NULL') THEN
   		l_store_hier_lfd := NULL;
	 ELSE 
   		l_store_hier_lfd := to_number(pi_store_hier_lfd);	
   END IF;
   --
   l_message := NULL;
   --
   l_message := zb100k01.os_resend(l_stichtag,l_store_hier_lfd);
   --
   IF   l_message  IS NOT  NULL
   THEN
        RAISE e_RC;
   END  IF;
   --
   COMMIT;
   --
EXCEPTION 
   WHEN e_RC THEN
      --
      DBMS_OUTPUT.PUT_LINE('ERROR :  ' || l_message );
      RAISE_APPLICATION_ERROR( -20001,'Message: ' || l_message );
      --
   WHEN OTHERS THEN
      --
      l_message := SQLERRM;
      DBMS_OUTPUT.PUT_LINE('ERROR : ' || l_message);
      RAISE_APPLICATION_ERROR( -20001,'Message: ' || l_message );
      --
END;
/
EXIT
