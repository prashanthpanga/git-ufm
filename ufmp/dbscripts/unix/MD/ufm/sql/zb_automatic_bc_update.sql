SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         zb_automatic_bc_update.sql
 *   Author:       M.Freyt
 *   Version:      9.2.400.1
 *   Purpose:      calls for all not closed projects the function
 *                 zb300k01.verarbeite_sort_list to update the 
 *                 blocking code of articles in MMS-CB according to UFM status. 
 *
 *   Parameter   : none
 *
 *   Result      : 0 = aborted abnormally => check ZB_T_MELDUNGEN in database
 *                 1 = finished successfully
 *
 *   Changeindex:
 *   Index  Date        Name    description
 *   #1     22.04.2010  MFR     initial creation
 * ==============================================================================
 */

DECLARE
  
  l_message		NUMBER(1);
  --
  e_RC            EXCEPTION;
  --
BEGIN
   --
   l_message    := 0;
   --
   l_message    := zb150k01.automatic_bc_update;
   --
   IF   l_message  != 1
   THEN
        RAISE e_RC;
   END  IF;
   --
   COMMIT;
   --
EXCEPTION 
   WHEN e_RC THEN
      --
      DBMS_OUTPUT.PUT_LINE('ERRORCODE :  ' || l_message ||' // Check ZB_T_MELDUNGEN where TYPE = ''AUTOMATIC_BC_UPDATE'' ');
      RAISE_APPLICATION_ERROR( -20001,'ERRORCODE: ' || l_message ||' // Check ZB_T_MELDUNGEN where TYPE = ''AUTOMATIC_BC_UPDATE'' ');
      --
   WHEN OTHERS THEN
      --
      l_message := SQLERRM;
      DBMS_OUTPUT.PUT_LINE('ERROR:  ' || l_message ||' // Check ZB_T_MELDUNGEN where TYPE = ''AUTOMATIC_BC_UPDATE'' ');
      RAISE_APPLICATION_ERROR( -20001,'ERROR: ' || l_message ||' // Check ZB_T_MELDUNGEN where TYPE = ''AUTOMATIC_BC_UPDATE'' ');
      --
END;
/
