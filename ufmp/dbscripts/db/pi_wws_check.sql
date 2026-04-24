prompt .
prompt . Cxx : Connect as &&pi_common_user at &&pi_connect
prompt .

connect &&pi_common_user/&&pi_common_pw.@&&pi_connect

set feedback off
set serveroutput on

spool &&pi_spool_path.&&pi_hyphen.patch_&&pi_release._&&pi_connect._pi_wws_check_1.sql

prompt prompt Database is &&pi_connect

DECLARE
  vi_pi_wws	varchar2(100);
BEGIN

BEGIN
  select  n_value
    into  vi_pi_wws
    from  c02_parameters
    where name = 'PI_WWS';

exception when no_data_found then
    dbms_output.put_line ('prompt ORA-Selfdefined1: There is no value for PI_WWS in table C02_PARAMETERS!!');
    dbms_output.put_line ('exit');
END;

if vi_pi_wws is null then
    dbms_output.put_line ('prompt ORA-Selfdefined2: PI_WWS in C02_PARAMETERS is NULL, please add value');
    dbms_output.put_line ('exit');
elsif (vi_pi_wws <> &&pi_wws) then
    dbms_output.put_line ('prompt ORA-Selfdefined3: PI_WWS in C02_PARAMETERS and in Patch used pi_wws ');
    dbms_output.put_line ('prompt are deffierent. ');
    dbms_output.put_line ('prompt PI_WWS from C02_PARAMETERS is ' || vi_pi_wws);
    dbms_output.put_line ('prompt In Patch used is ' || &&pi_wws || '!!!');
    dbms_output.put_line ('exit');
else
    dbms_output.put_line ('prompt PI_WWS in C02_PARAMETERS is ' || vi_pi_wws);
    dbms_output.put_line ('prompt In Patch used PI_WWS is ' || &&pi_wws);
    dbms_output.put_line ('prompt Patch continues!');
end if;

END;
/


spool off

spool &&pi_spool_path.&&pi_hyphen.patch_&&pi_release._&&pi_connect._pi_wws_check_1_&&pi_timestamp..log

@&&pi_spool_path.&&pi_hyphen.patch_&&pi_release._&&pi_connect._pi_wws_check_1.sql

spool off