PROMPT  create type t_obj_weekDays
PROMPT ***********************************************************************************************************
PROMPT * Script t_obj_weekDays.typ 
PROMPT ***********************************************************************************************************
PROMPT

REM ---------------------------------------------------------------------------------------------------------
REM History
REM ---------------------------------------------------------------------------------------------------------
REM Date        Version     Author          Description
REM ----------- ----------- --------------  -----------------------------------------------------------------
REM 28.12.2015  16.1.200      BSR            1EGT211384--new parameter for shifting OPL on Saturday

-- drop table collection
begin
for i in ( select 1 from user_types where 1=1 and type_name ='WEEKDAYSTYP' )  loop 
 execute immediate 'drop type weekDaysTyp ';
 end loop;
end ;
/

-- drop type object 
begin
for i in ( select 1 from user_objects where 1=1 and object_name ='T_OBJ_WEEKDAYS' )  loop 
 execute immediate 'drop type T_OBJ_WEEKDAYS ';
 end loop;
end ;
/

-- create type object 
create or replace TYPE t_obj_weekDays   IS object 
   (
       weekDay                    VARCHAR2 (10)
    ,  isHoliday                  NUMBER(1)  
    )
/

-- create  table   type 
create    TYPE weekDaysTyp IS TABLE OF t_obj_weekDays 
/

create or replace public synonym  t_obj_weekDays for t_obj_weekDays
/

create or replace public synonym  weekDaysTyp for weekDaysTyp   
/
 