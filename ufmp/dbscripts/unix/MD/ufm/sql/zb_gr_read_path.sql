SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET FEEDBACK OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

DECLARE
  --
  l_message		varchar2(2000);
  --
  e_RC            EXCEPTION;
  --
BEGIN
   --
   l_message    := NULL;
   --
   select zb010k01.get_c_value('IMPORT_GR_DIR') into l_message from dual;
   --
   IF   l_message  IS NOT  NULL
   THEN
        DBMS_OUTPUT.PUT_LINE(trim(l_message));

   ELSE
        RAISE e_RC;          
   END  IF;
   --
  
   --
EXCEPTION 
   WHEN e_RC THEN
      --
      DBMS_OUTPUT.PUT_LINE('ERROR : May be C02-Parameter IMPORT_GR_DIR not set! ' || l_message);
      RAISE_APPLICATION_ERROR( -20001,'Message: ' || l_message );
      --
   WHEN OTHERS THEN
      --
      l_message := SQLERRM;
      DBMS_OUTPUT.PUT_LINE('ERROR : ' || l_message);
      RAISE_APPLICATION_ERROR( -20001,'Message: ' || l_message );
      --
END;

