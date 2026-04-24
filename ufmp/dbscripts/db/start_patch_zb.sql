define v_ue_nr 	= zb1116263a
define v_instanz = DE_REAL_EW_121


col v_date1 new_value v_date NOPRINT
select to_char(sysdate, 'YYYYMMDD') v_date1 from dual;

start K:\all_patches_dba\zb\&v_ue_nr\&v_ue_nr._e.sql K:\all_patches_dba\zb\&v_ue_nr K:\all_patches_dba\Parameterfiles\ &v_instanz &v_date
 
undefine v_ue_nr 
undefine v_instanz 
undefine v_date 
