--------------------------------------------------------------------------------
-- zb_reorg.sql
--
-- reorganisation of tables of replication service
--
--------------------------------------------------------------------------------
-- Date         Author            Description                            Version
-- -----------  ----------------  -------------------------------------  -------
-- 15.03.2010   M.Debus           First release                          1.0.000
-- 23.03.2010   M.Freyt           removed the moving of tables to        1.0.001
--                                another tablespace
-- 08.07.2010   M.Freyt           changed the place where spool files    1.0.002
--                                were written to.                     
-- 19.07.2011   D.Caumanns        added exception handling for request	 1.0.003
--								  of unusable indexes
-- 04.11.2011   D.Caumanns        returns sql error code if exists       1.0.004
--								  instead of 9
-- 23.11.2011   D.Caumanns        changed order, unusable indexes        1.0.005
--								  do not lead to abort of whole reorg
-- 14.02.2012   K.Laxma        Partition name is enclosed                1.0.006
--													   in double quotes for partion tables. 
-- 14.06.2012   M.Freyt           Global indices and analyzes on         1.0.007
--                                partioned tables will now be processed 
--                                at the end.
-- 29.05.2013   M.Freyt           Index and Table data can have a        1.0.008
--                                different amount of partitions.
--                                Therefore they have to be reorganized
--                                separately
--27.01.2016   Manoj			Job fails due to buffer overflow        
--------------------------------------------------------------------------------
--
--
WHENEVER SQLERROR EXIT SQL.SQLCODE
-- WHENEVER SQLERROR EXIT 9
-- WHENEVER OSERROR  EXIT 10
--
--
SET ECHO         OFF
SET FEEDBACK     OFF
SET HEADING      OFF
SET LINESIZE     1000
SET PAGESIZE     1000
SET SERVEROUTPUT ON
--SET TERMOUT      OFF
SET TIMING       OFF
SET TRIMSPOOL    ON
SET VERIFY       OFF
--
--
COL DATUM     NEW_VALUE DATUM
SELECT 'HEUTE                      : ',
       SUBSTR (TO_CHAR (SYSDATE, 'YYYYMMDD'), 1, 8) DATUM FROM dual;
--
--
COL ZEITPUNKT NEW_VALUE ZEITPUNKT
SELECT 'ZEITPUNKT                  : ',
       SUBSTR (TO_CHAR (SYSDATE, 'YYYYMMDD_HH24MISS'), 1, 15) ZEITPUNKT FROM dual;
--
--
COL INSTANCE  NEW_VALUE INSTANCE
SELECT name INSTANCE
FROM   v$containers;
--
--
-- zum lokalen testen: 
--SPOOL c:\temp\zb_REORG_&INSTANCE._&ZEITPUNKT..sql
--
-- produktiv
SPOOL $ENV_LOG_DIR/zb_REORG_&INSTANCE._&ZEITPUNKT..sql
--
--
PROMPT SET HEADING OFF
--
--
--zum lokalen testen:
--PROMPT SPOOL c:\temp\zb_REORG_&INSTANCE._&ZEITPUNKT..log
--
-- produktiv:
PROMPT SPOOL $ENV_LOG_DIR/zb_REORG_&INSTANCE._&ZEITPUNKT..log

--
--
PROMPT SET TERMOUT ON
--
--
PROMPT SELECT 'Database   : ' || name FROM v$containers
PROMPT /
PROMPT SELECT 'Starttime  : ' || TO_CHAR (SYSDATE, 'DD.MM.YYYY HH24:MI:SS') FROM dual
PROMPT /
--PROMPT SET TERMOUT OFF
--
--
DECLARE
BEGIN
  DBMS_OUTPUT.ENABLE(1000000);
  --
  -- Non partioned tables
  FOR r_tab IN (SELECT   owner,
                         table_name,
                         tablespace_name,
                         initial_extent,
                         NVL (next_extent, 65536) next_extent,
                         max_extents,
                         NVL (pct_increase, 0) pct_increase
                FROM     dba_tables
                WHERE    table_name IN     (SELECT table_name
                                            FROM   zb_reorg_table
                                            where reorg = 1
                                           )
                AND      table_name NOT IN (SELECT table_name
                                            FROM   dba_tab_partitions
                                            WHERE  table_owner = UPPER ('&1')
                                           )
                AND      owner           = UPPER ('&1')
                ORDER BY table_name
               )
  LOOP
    DBMS_OUTPUT.ENABLE(100000);
    DBMS_OUTPUT.PUT_LINE('ALTER TABLESPACE ' || r_tab.tablespace_name || ' COALESCE;');
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT ON');
    DBMS_OUTPUT.PUT_LINE('PROMPT Move table    ' || r_tab.owner || '.' || r_tab.table_name );
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT OFF');
    DBMS_OUTPUT.PUT_LINE('ALTER TABLE ' || r_tab.owner || '.' || r_tab.table_name || ' MOVE;');
    --DBMS_OUTPUT.PUT_LINE('STORAGE (INITIAL ' || r_tab.initial_extent || ' NEXT ' || r_tab.next_extent ||
    --                     ' MAXEXTENTS ' || r_tab.max_extents || ' PCTINCREASE ' || r_tab.pct_increase || ');');
    DBMS_OUTPUT.PUT_LINE('--');
    --
    FOR r_ind IN (SELECT owner,
                         table_name,
                         index_name,
                         tablespace_name
                  FROM   dba_indexes
                  WHERE  owner      = r_tab.owner
                  AND    table_name = r_tab.table_name
                 )
    LOOP
      DBMS_OUTPUT.ENABLE(100000);
      DBMS_OUTPUT.PUT_LINE('ALTER TABLESPACE ' || r_ind.tablespace_name || ' COALESCE;');
      DBMS_OUTPUT.PUT_LINE('SET TERMOUT ON');
      DBMS_OUTPUT.PUT_LINE('PROMPT Rebuild Index ' || r_ind.owner || '.' || r_ind.index_name);
      DBMS_OUTPUT.PUT_LINE('SET TERMOUT OFF');
      DBMS_OUTPUT.PUT_LINE('ALTER INDEX ' || r_ind.owner || '.'|| r_ind.index_name ||
                           ' REBUILD TABLESPACE ' || r_ind.tablespace_name || ';');
    END LOOP;
    --
    DBMS_OUTPUT.ENABLE(100000);
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT ON');
    DBMS_OUTPUT.PUT_LINE('PROMPT Analyze table ' || r_tab.owner || '.' || r_tab.table_name);
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT OFF');
    DBMS_OUTPUT.PUT_LINE('EXEC METRO_STATS.GEN_STATS (ownname => ''' || r_tab.owner || ''', tabname => ''' || r_tab.table_name || ''', method => ''' || 'ESTIMATE' || ''');');
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT ON');
    DBMS_OUTPUT.PUT_LINE('--');
  END LOOP;
  --
  -- Partioned tables
  FOR r_tab_part IN (SELECT   table_owner,
                              table_name,
                              partition_name,
                              tablespace_name,
                              initial_extent,
                              NVL (next_extent, 65536) next_extent,
                              max_extent,
                              NVL (pct_increase, 0) pct_increase
                     FROM     dba_tab_partitions
                     WHERE    table_name IN (SELECT table_name
                                             FROM   zb_reorg_table
                                             where reorg = 1
                                            )
                     AND      table_owner       = UPPER ('&1')
                     ORDER BY table_name,
                              partition_name
                    )
  LOOP
    DBMS_OUTPUT.ENABLE(100000);
    DBMS_OUTPUT.PUT_LINE('ALTER TABLESPACE ' || r_tab_part.tablespace_name || ' COALESCE;');
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT ON');
    DBMS_OUTPUT.PUT_LINE('PROMPT Move table    ' || r_tab_part.table_owner || '.' || r_tab_part.table_name || ' with partition ' || r_tab_part.partition_name );
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT OFF');
    DBMS_OUTPUT.PUT_LINE('ALTER TABLE ' || r_tab_part.table_owner || '.' || r_tab_part.table_name || ' MOVE PARTITION ' ||'"'|| r_tab_part.partition_name ||'";');
    --DBMS_OUTPUT.PUT_LINE(' STORAGE (INITIAL ' || r_tab_part.initial_extent || ' NEXT ' || r_tab_part.next_extent ||
    --                     ' MAXEXTENTS ' || r_tab_part.max_extent || ' PCTINCREASE ' || r_tab_part.pct_increase || ');');
    DBMS_OUTPUT.PUT_LINE('--');
    --
    --
  END LOOP;
	--
	-- Rebuild Partitioned indices
  FOR r_ind_part IN (SELECT b.index_owner,
                            b.index_name,
                            b.partition_name,
                            b.tablespace_name
                     FROM   dba_indexes a, dba_ind_partitions b
                     WHERE  b.index_owner    =    UPPER ('&1')
                     AND    a.index_name     = b.index_name
                     AND    a.owner = b.index_owner
                     AND    a.table_owner = UPPER ('&1')
                     AND    a.table_name in ( SELECT table_name
                                             FROM   zb_reorg_table
                                             where reorg = 1)
                    )
  LOOP
    DBMS_OUTPUT.ENABLE(100000);
    DBMS_OUTPUT.PUT_LINE('ALTER TABLESPACE ' || r_ind_part.tablespace_name || ' COALESCE;');
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT ON');
    DBMS_OUTPUT.PUT_LINE('PROMPT Rebuild Index ' || r_ind_part.index_owner || '.' || r_ind_part.index_name || ' PARTITION ' || r_ind_part.partition_name);
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT OFF');
    DBMS_OUTPUT.PUT_LINE('ALTER INDEX ' || r_ind_part.index_owner || '.'|| r_ind_part.index_name ||
                         ' REBUILD PARTITION '||'"'|| r_ind_part.partition_name ||'"'|| ' TABLESPACE ' || r_ind_part.tablespace_name || ';');
  END LOOP;
 
  --
  -- Reorg global indices for the partitioned tables
  FOR r_tab_part IN (SELECT   table_owner,
                              table_name,
                              tablespace_name
                     FROM     dba_tab_partitions
                     WHERE    table_name IN (SELECT table_name
                                             FROM   zb_reorg_table
                                             where reorg = 1
                                            )
                     AND      table_owner       = UPPER ('&1')
                     GROUP BY table_owner, table_name, tablespace_name
                     ORDER BY table_name)
  LOOP
  --
    FOR r_ind_part IN (SELECT owner,
                              table_name,
                              index_name,
                              tablespace_name
                       FROM   dba_indexes
                       WHERE  owner      = r_tab_part.table_owner
                       AND    table_name = r_tab_part.table_name
                       AND    tablespace_name IS NOT NULL
                      )
    LOOP
      DBMS_OUTPUT.ENABLE(100000);
      DBMS_OUTPUT.PUT_LINE('ALTER TABLESPACE ' || r_ind_part.tablespace_name || ' COALESCE;');
      DBMS_OUTPUT.PUT_LINE('SET TERMOUT ON');
      DBMS_OUTPUT.PUT_LINE('PROMPT Rebuild Index ' || r_ind_part.owner || '.' || r_ind_part.index_name);
      DBMS_OUTPUT.PUT_LINE('SET TERMOUT OFF');
      DBMS_OUTPUT.PUT_LINE('ALTER INDEX ' || r_ind_part.owner || '.'|| r_ind_part.index_name ||
                           ' REBUILD TABLESPACE ' || r_ind_part.tablespace_name || ';');
    END LOOP;
  -- 
  -- analyze partitioned tables
  --
    DBMS_OUTPUT.ENABLE(100000);
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT ON');
    DBMS_OUTPUT.PUT_LINE('PROMPT Analyze table ' || r_tab_part.table_owner || '.' || r_tab_part.table_name);
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT OFF');
    DBMS_OUTPUT.PUT_LINE('EXEC METRO_STATS.GEN_STATS (ownname => ''' || r_tab_part.table_owner || ''', tabname => ''' || r_tab_part.table_name || ''', method => ''' || 'ESTIMATE' || ''');');
    DBMS_OUTPUT.PUT_LINE('SET TERMOUT ON');
    DBMS_OUTPUT.PUT_LINE('--');
  
	--
  END LOOP;
  
EXCEPTION
  WHEN OTHERS THEN
    DBMS_OUTPUT.PUT_LINE(SQLERRM);
	zb010k01.log_msg('ZB_REORG','UnExpected Error: '|| SQLERRM,'E',SQLERRM);
    RAISE PROGRAM_ERROR;
END;
/
--
--
PROMPT SELECT 'Endtime    : ' || TO_CHAR (SYSDATE, 'DD.MM.YYYY HH24:MI:SS') FROM dual
PROMPT /
--
--
PROMPT SET TERMOUT ON
PROMPT SPOOL OFF
--
--
SPOOL OFF
-- zum lokalen testen:
--@c:\temp\zb_REORG_&INSTANCE._&ZEITPUNKT..sql
--
-- produktiv
@$ENV_LOG_DIR/zb_REORG_&INSTANCE._&ZEITPUNKT..sql
--
--
PROMPT SELECT 'Indexes, which are unusable: ' FROM dual
PROMPT /
--
--
PROMPT SELECT index_name FROM dba_indexes WHERE owner = UPPER ('&1') AND status LIKE 'UNUSABLE%'
PROMPT /
--
--
DECLARE
    a NUMBER;
    INDEX_FEHLER   EXCEPTION;
    PRAGMA EXCEPTION_INIT (INDEX_FEHLER, -20000);
BEGIN
	DBMS_OUTPUT.ENABLE(1000000);
	
    SELECT COUNT(index_name) 
    INTO a
    FROM dba_indexes 
    WHERE owner = UPPER ('&1') AND status LIKE 'UNUSABLE%';
    
    IF a > 0
    THEN
        raise_application_error ( -20000 , 'ATTENTION: ' || a || ' unusable indexes found!');
    END IF;
    
EXCEPTION 
    WHEN INDEX_FEHLER THEN
        DBMS_OUTPUT.PUT_LINE(SQLERRM);
		zb010k01.log_msg('ZB_REORG','UnExpected Error: '|| SQLERRM,'E',SQLERRM);
        RAISE INDEX_FEHLER;
END;
/
--
--
SET HEADING ON
SET TERMOUT ON
SET TIMING  ON
