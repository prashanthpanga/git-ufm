
REM  angelegt 21.11.2002 R.Grasmück                                              @T:\ORAP1\INST\ADMIN\sh_invalid_obj

set verify off feedback off heading on lines 121 pages 333

column owner               format a21  
column object_type         format a19 
column object_name         format a34  
column count(*)            format 99G999   heading Anzahl 

break on report
compute sum  of count(*) on report

PROMPT 
PROMPT >
PROMPT >>>  vorhandene Invalide aus dba_objects :
PROMPT >

select owner,  count(*)  
from dba_objects 
where status  = 'INVALID' 
and owner in 
('NWE','TABSYS','DBART','DBBEW','DBLI','BASISD','COMMON','SCHNITTST','ZL','ZB','MEP','MGEKOND','MGE_ALLG','BS','MMS_IMPORT','PUBLIC')
group by owner;  
PROMPT

break on owner skip 1

select owner, object_name, object_type, 
       substr(to_char(CREATED      , 'DD.MM.YYYY HH24:MI   '), 1, 21) created,  
       substr(to_char(LAST_DDL_TIME, 'DD.MM.YYYY HH24:MI'   ), 1, 18) last_ddl  
 from dba_objects  
where status   = 'INVALID' 
and owner in 
('NWE','TABSYS','DBART','DBBEW','DBLI','BASISD','COMMON','SCHNITTST','ZL','ZB','MEP','MGEKOND','MGE_ALLG','BS','MMS_IMPORT','PUBLIC')
order by owner, object_name ;

PROMPT

clear breaks columns compute
set pages 0  feedback on 

