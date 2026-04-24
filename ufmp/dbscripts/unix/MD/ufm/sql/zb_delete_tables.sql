SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         zb_delete_tables.sql
 *   Author:       Udo Scheffer
 *   Version:      10.1.000
 *   Purpose:      delete not longer used content from the followng table
 * 
 *								 MA_T_VK_PREIS_PFLEGE_UFM
 
 *   Parameter   : none
 *
 *
 *   Changeindex:
 *   Index  Date        Name    description
 *   #1     06.05.2010  US      initial creation
 *   #2     11.06.2010  MK      added db-link and Log in zb_t_meldungen
 *   #3     14.06.2010  MK      changed where-clause for delete-Statement to <= 
 *   #4     16.06.2010  MK      relocate the deletion into the db (because of db-link) 
 *   #4     19.08.2010  US      new procedure call delete_ufm_tables
 * ==============================================================================
 */

DECLARE
  
 l_message		varchar2(2000);
  --
  e_RC            EXCEPTION;

BEGIN
   --
   zb300k01.delete_ufm_tables;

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

END;
/
