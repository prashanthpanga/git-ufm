SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_ORDERSCHEMA_EXPORT.SQL
 *   Autor:        H. Kalk (Comet-Software-Beratung)
 *   Version   :   1.0.000
 *   Aufgabe:      Create Orderschema for export
 *
 *   Parameter   : Orderschema
 *                 valid from     YYYYMMDD
 *                 valid to       YYYYMMDD
 *                 is deleted     TRUE/FALSE
 *
 *   Ausgabewert : keine
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     03.07.2008  HKa     Erstellt
 * ==============================================================================
 */

DECLARE
  --
  l_orderschema   NUMBER;
  --
  l_valid_from    DATE;
  --
  l_valid_to      DATE;
  --
  l_is_deleted    VARCHAR2(10);
  l_b_is_deleted  BOOLEAN;
  --  
  l_message       VARCHAR2(2000);
  --
  --
  e_RC            EXCEPTION;
  --
BEGIN
   --
   BEGIN
      l_orderschema := &1;
   EXCEPTION
      WHEN OTHERS THEN
           l_message := 'Wrong format ORDERSCHEMA';
           RAISE e_RC;
   END;
   --
   BEGIN
      l_valid_from  := TO_DATE( '&2', 'YYYYMMDD');
   EXCEPTION
      WHEN OTHERS THEN
           l_message := 'Wrong format VALID FROM';
           RAISE e_RC;
   END;
   --
   BEGIN
      l_valid_to    := TO_DATE( '&3', 'YYYYMMDD');
   EXCEPTION
      WHEN OTHERS THEN
           l_message := 'Wrong format VALID TO';
           RAISE e_RC;
   END;
   --
   BEGIN
      l_is_deleted  := '&4';
   EXCEPTION
      WHEN OTHERS THEN
           l_message := 'Wrong format IS DELETED';
           RAISE e_RC;
   END;
   -- 
   IF   UPPER(l_is_deleted) = 'TRUE' 
   THEN
        l_b_is_deleted := TRUE;
   ELSE
        l_b_is_deleted := FALSE;
   END  IF;
   --
   l_message := NULL;
   --
   l_message := zb150k01.export_152_orderscheme( l_orderschema
                                            , l_valid_from
                                            , l_valid_to
                                            , l_b_is_deleted 
                                            );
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
