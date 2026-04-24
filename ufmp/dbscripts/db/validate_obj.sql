
REM  angelegt  03.08.2001 R.Grasmück                                              @J:\ORAP1\INST\ADMIN\validate_obj
REM  erweitert 20.10.2009 S.Gebert,  fuer Synonym-Compile + SYS-/SYSTEM-Anmeldung direkt in Skript + PUBLIC-User
REM  erweitert 12.01.2010 HJ.Espenhain, Materialized Views aufgenommen
REM  erweitert 22.03.2010 W.Dannhauer+S.Gebert, alter system flush shared_pool aufgenommen

prompt .
prompt . Y1 : Connect als &&pi_sys_user bei &&pi_connect als SYSDBA
prompt .

connect &&pi_sys_user/&&pi_sys_pw.@&&pi_connect.&&pi_as_sysdba

set serveroutput on 
set verify off feedback off heading off echo off
set trimspool on
set lines 2000 pages 0


alter system flush shared_pool;
alter system flush shared_pool;
alter system flush shared_pool;


PROMPT >>>  
PROMPT >>>  Kompilierung invalider DB-Objekte  ...
PROMPT >>>  

DECLARE
 obj_number number       :=  0   ;
 obj_name   varchar2(35) := 'XXX';
 obj_type   varchar2(35) := 'XXX';
 owner      varchar2(40) 	 ; 

 cursor C1 is select owner, object_id, object_name, object_type,
           'ALTER ' || decode (object_type,
                               'VIEW',          'VIEW ',
                               'PROCEDURE',     'PROCEDURE ',
                               'FUNCTION',      'FUNCTION ',
                               'MATERIALIZED VIEW',       'MATERIALIZED VIEW ',
                               'PACKAGE',       'PACKAGE ',
                               'PACKAGE BODY',  'PACKAGE ',
                               'TRIGGER',       'TRIGGER ',
                               'TYPE',          'TYPE ',
                               'TYPE BODY',     'TYPE ',
                               ' ') ||
           '"' ||owner||'"."'||object_name || '" COMPILE ' ||
                       decode (object_type,
                               'PACKAGE',       'SPECIFICATION',
                               'PACKAGE BODY',  'BODY',
                               'TYPE',          'SPECIFICATION',
                               'TYPE BODY',     'BODY',
                               ' ')
           from dba_objects
           where object_id > obj_number
           and   status    = 'INVALID' 
           and   object_type in ('VIEW','PROCEDURE','FUNCTION','PACKAGE','PACKAGE BODY','TRIGGER','TYPE','TYPE BODY', 'MATERIALIZED VIEW')
	UNION
	   select owner, object_id, object_name, object_type,
           'ALTER ' || decode (object_type,
                               'SYNONYM',          'PUBLIC SYNONYM ',
                                  ' ') ||
           '"' ||object_name || '" COMPILE '
           from dba_objects
           where object_id > obj_number
           and   status    = 'INVALID' 
           and   object_type in ('SYNONYM')
	   and   owner     = 'PUBLIC'
	UNION
	   select owner, object_id, object_name, object_type,
           'ALTER ' || decode (object_type,
                               'SYNONYM',          'SYNONYM ',
                                  ' ') ||
 	   '"' ||owner||'"."'||object_name || '" COMPILE '
           from dba_objects
           where object_id > obj_number
           and   status    = 'INVALID' 
           and   object_type in ('SYNONYM')
	   and   owner     != 'PUBLIC'
        order by 2;


  DDL_CURSOR integer;
  ddl_statement  varchar2(200);
  iterations     number;
  loop_count     number;
  my_err         number;
  validate       number;
  v_dummy        number;
  new_status     varchar2(20);
BEGIN
 dbms_output.enable(5000000);
 dbms_output.put_line(chr(10));
 loop_count := 0;
 -- To make sure we eventually stop, pick a max number of iterations
 select count(*) into iterations 
 from dba_objects 
 where  status = 'INVALID'  
 and    object_type in ('VIEW','PROCEDURE','FUNCTION','PACKAGE','PACKAGE BODY','TRIGGER','TYPE','TYPE BODY','SYNONYM', 'MATERIALIZED VIEW');
 
 DDL_CURSOR := dbms_sql.open_cursor;
 OPEN C1;

 LOOP

   BEGIN
     FETCH C1 INTO owner, obj_number, obj_name, obj_type, ddl_statement;
     EXIT WHEN C1%NOTFOUND OR loop_count > iterations;
   EXCEPTION
    WHEN OTHERS THEN
      my_err := SQLCODE;
      IF my_err = -1555 THEN -- snapshot too old, re-execute fetch query
       CLOSE C1;
       -- Here is why C1 orders by obj#.  When we restart the query, we 
       -- will only find object with obj# greater than the last one tried.
       -- This keeps us from re-trying objects that failed.
       OPEN  C1;
       GOTO continue;
      ELSE
       RAISE;
      END IF;
   END;

   -- Check to see if already validated as a result of earlier compiles
   select count(*) into validate 
   from dba_objects 
   where object_id = obj_number 
   and   status    = 'INVALID';

   IF validate = 1 THEN
     BEGIN

       -- Issue the Alter Statement  (Parse implicitly executes DDLs)
       dbms_sql.parse(DDL_CURSOR, ddl_statement, dbms_sql.native);
       
       select status into new_status from dba_objects where object_id = obj_number;

     EXCEPTION
       WHEN OTHERS THEN
          dbms_output.put_line(rpad(owner,15, '.') ||' : '||rpad(obj_name,25)||' ('||
                               rpad(obj_type  ||')',15)||' : Fehler - '||substr(SQLERRM,1,182));

     END;
   END IF;

 <<continue>>
   loop_count := loop_count + 1;
 END LOOP;
 dbms_sql.close_cursor(DDL_CURSOR);
 CLOSE C1;

END;
/

break on owner skip 1
set verify off feedback on heading on 
set lines 121 pages 333
column owner               format a17  
column object_type         format a19 
column object_name         format a34  

PROMPT
PROMPT >>>  
PROMPT >>>  verbleibende Invalide aus dba_objects :
PROMPT >>>  
PROMPT
select owner, object_name, object_type, 
       substr(to_char(LAST_DDL_TIME, 'DD.MM.YYYY HH24:MI'), 1, 18) last_ddl  
 from dba_objects  
where status   = 'INVALID' 
and owner in 
('NWE','TABSYS','DBART','DBBEW','DBLI','BASISD','COMMON','SCHNITTST','ZL','ZB','MEP','MGEKOND','MGE_ALLG','BS','MMS_IMPORT','PUBLIC')
order by owner, object_name ;

PROMPT

clear breaks columns
set pages 42

prompt .
prompt . Y2 : Connect als &&pi_system_user bei &&pi_connect
prompt .

connect &&pi_system_user/&&pi_system_pw.@&&pi_connect
