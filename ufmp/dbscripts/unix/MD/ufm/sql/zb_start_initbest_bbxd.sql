SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_START_INITBEST.SQL
 *   Autor:        P. Melzener (Comet-Software-Beratung)
 *   Version   :   1.0.000
 *   Aufgabe:      Start des Nightrun
 *
 *   Parameter   : 1. Hier_LFD der VL        ( NULL=alle oder z.B. DE-MCC = 2711)
 *                 2. Bestelltag             ( NULL oder DD.MM.YYYY )
 *                 3. OffSet zum Bestelltag  ( NULL oder numerischer Wert)
 *                 4. Selektion Projekt      ( NULL oder Projekt-ID)
 *                 5. not_use_init           ( NULL oder 1 -> ZB_INIT_INITBEST.SQL nicht gelaufen)
 *                 6. not_use_c02_trans_dat  ( NULL oder 1 -> do not use the c02 parameter for order date)
 *
 *   Ausgabewert : keine
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     12.05.2010  PMe     Erstellt
 *   #2     29.06.2010  MFR     additionally initializes the c02_parameters 
 *                              for the store import. e.g. BKZ1_1, BKZ_1_2 etc.
 *   #3     21.11.2011  DCA     IM20131448 additional parameter for initialization of order date (trans_dat)
 * ==============================================================================
 */

DECLARE
  --
  l_hier_lfd_vl   			NUMBER;
  l_trans_dat     			DATE;
  l_dateoffset    			NUMBER;
  l_projekt       			NUMBER;
  l_not_use_init  			NUMBER;
  l_not_use_c02_trans_dat 	NUMBER;
  --
  l_starting_date DATE; --#2
  l_c02_init_date_offset NUMBER := NULL; --#2
  --
  l_char          VARCHAR2(100);
  --
  l_message		  VARCHAR2(2000);
  --
  e_RC            EXCEPTION;
  --
  -- get all HIER_LFD_VL
  --
  CURSOR  c_vl
  IS
          SELECT hier_lfd
            FROM ZB_VL
           WHERE kz_aktiv = 1
		   AND sub_in_hier_lfd is null
  ;
  --

  l_lastrundate  date;
  l_nr_multi_msg varchar2(2000);
  L_NR_MULTI_DAYS varchar2(2);

BEGIN

zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'START nightrun Job for BBXD' , 'I' );
L_NR_MULTI_DAYS := c02k01.c02p01_get_par_c ('ZB','NR_MULTIPLE_DAYS','N');
   --
   -- get current date to be later able to check if the date changed 
   --
   l_starting_date := TRUNC(SYSDATE);  -- Always trunc(sysdate)
   --
   -- Get Parameter HIER_LFD_VL
   --
   l_char := '&1';
   --
   IF  UPPER(l_char) = 'NULL'
   THEN
       l_hier_lfd_vl := NULL;
   ELSE
       l_hier_lfd_vl := &1;
   END IF;
   --
   -- Get Parameter TRANS_DAT
   --
   l_char := '&2';
   --
   IF  UPPER(l_char) = 'NULL'
   THEN
       l_trans_dat := NULL;
   ELSE
       l_trans_dat := TO_DATE( l_char, 'DD.MM.YYYY' );
   END IF;
   --
   -- Get Parameter Date_OffSet
   --
   l_char := '&3';
   --
   IF  UPPER(l_char) = 'NULL'
   THEN
       l_dateoffset := NULL;
   ELSE
       l_dateoffset := &3;
   END IF;
   --
   -- Get Parameter Projekt
   --
   l_char := '&4';
   --
   IF  UPPER(l_char) = 'NULL'
   THEN
       l_projekt := NULL;
   ELSE
       l_projekt := &4;
   END IF;
   --
   -- Get Parameter NOT_USE_INIT
   --
   l_char := '&5';
   --
   IF  UPPER(l_char) = 'NULL'
   THEN
       l_not_use_init := NULL;
   ELSE
       l_not_use_init := &5;
   END IF;
   --
   -- Get Parameter NOT_USE_C02_TRANS_DAT
   --
   l_char := '&6';
   --
   IF  UPPER(l_char) = 'NULL'
   THEN
       l_not_use_c02_trans_dat := NULL;
   ELSE
       l_not_use_c02_trans_dat := &6;
   END IF;
   --
   -- -----------------------------------------------------------------------
   -- Start Nightrun fuer eingegebene HIER_LFD_VL
   -- -----------------------------------------------------------------------
   --

			-- Update status to NEW for the trans_dat
			l_nr_multi_msg := zb480k01.update_nr_days_init_status(l_starting_date, null, 'BBXD', 'FIN', 'ERR', 'NEW');
			
			-- Fetch trans_dat
			l_trans_dat:= zb480k01.get_nr_init_run_date(l_starting_date,'BBXD','FIN','NEW',NULL);

			if l_trans_dat is null then
				if L_NR_MULTI_DAYS = 'J' then
				zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'Trans_dat is null for NR_MULTIPLE_DAYS', 'I' );
				else
				zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'Trans_dat is null for Nightrun', 'I' );
				end if;
				goto endjob;
			end if;

			-- Update status to RUN for the trans_dat
			l_nr_multi_msg := zb480k01.update_nr_days_init_status(l_starting_date, l_trans_dat, 'BBXD', 'FIN', 'NEW', 'RUN');
		
			if l_nr_multi_msg is not null then
				zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'Unable to update status to RUN for trans_dat : ' || l_trans_dat || '; ' || SQLCODE || '--' || SQLERRM  , 'E' );
				DBMS_OUTPUT.PUT_LINE('ERROR : Unable to update status to RUN for trans_dat : ' || l_trans_dat || SQLCODE || '--' || SQLERRM );
			end if;
		
	zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'l_trans_dat = ' || l_trans_dat , 'I' );

if l_trans_dat is not null then
	IF  l_hier_lfd_vl IS NOT NULL
	THEN
		l_message := NULL;
		--
		l_message := ZB450K01.INIT_BEST_BBXD( l_hier_lfd_vl, l_trans_dat, l_dateoffset, l_projekt, l_not_use_init, l_not_use_c02_trans_dat );
		--

		IF  l_message  IS NOT  NULL
		THEN
		   zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'ERROR : ZB450K01.INIT_BEST_BBXD; ' || l_message, 'E' );
		   DBMS_OUTPUT.PUT_LINE('ERROR : ZB450K01.INIT_BEST_BBXD' );
		   RAISE e_RC;
		ELSE
			l_lastrundate := C02K01.C02P03_GET_PAR_D ('ZB','TRANS_DAT_NIGHT_RUN',l_trans_dat);
			
			if l_lastrundate <= l_trans_dat then
				l_nr_multi_msg := zb480k01.update_c02_parameters(l_trans_dat, 'TRANS_DAT_NIGHT_RUN');
			end if;
		END IF;
		--
		COMMIT;
	   
		  --
	-- -----------------------------------------------------------------------
	-- Start Nightrun fuer alle HIER_LFD_VL
	-- -----------------------------------------------------------------------
	--
	ELSE
		FOR r_in IN c_vl
		LOOP
		   l_message := NULL;
		   --
		   l_message := ZB450K01.INIT_BEST_BBXD( r_in.hier_lfd, l_trans_dat, l_dateoffset, l_projekt, l_not_use_init, l_not_use_c02_trans_dat );
		   --

		   IF  l_message  IS NOT  NULL
		   THEN
				zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'ERROR : ZB450K01.INIT_BEST_BBXD; ' || l_message, 'E' );
				DBMS_OUTPUT.PUT_LINE('ERROR : ZB450K01.INIT_BEST_BBXD' );
				RAISE e_RC;
		   ELSE
				l_lastrundate := C02K01.C02P03_GET_PAR_D ('ZB','TRANS_DAT_NIGHT_RUN',l_trans_dat);
				
				if l_lastrundate <= l_trans_dat then
				 l_nr_multi_msg := zb480k01.update_c02_parameters(l_trans_dat, 'TRANS_DAT_NIGHT_RUN');
				end if;
		   END IF;
		   --
		   COMMIT;
		END LOOP;
	END IF;
end if;
   --
   -- #2 start 
   -- before updateing the c02_parameters BKZx_y, check if the SYSDATE has changed. 
   -- After that use the calculated offset when calling the initialization/update procedure for the c02_paramneters BKZx_y
   -- The c02_parameter for the BKZ needs to be valid for day of the next store import run.
   -- So as the nightrun normally starts the day before, we have to check if the offset has to be corrected. 
   -- e.g. next store run on 08.06.2010 
   -- start of the script on 07.06.2010 21:00 
   -- So if the script runs for more than 3 hours, than the offset has to be 0 else it has to be 1 
   -- example calculation for run on the same day: 07.06.2010 - 07.06.2010 = 0 => 1 + 0 = 1 => Offset = 1 
   -- => so in the procedure rt_bkz2 will be checked checked with TRUNC(SYSDATE+1)
   -- example calculation for run on the next day: 07.06.2010 - 08.06.2010 = -1 => 1 + (-1) = 0 => Offset = 0
   -- => so in the procedure rt_bkz2 will be checked checked with TRUNC(SYSDATE+0)
   --
   l_c02_init_date_offset := 1 + l_starting_date - TRUNC(SYSDATE); 
   
   -- 
   -- call the c02_parameters BKZx_y upate procedure
   --
   l_message := NULL;
		l_message := zb500k01.init_c02_parameters_bkz(l_c02_init_date_offset);
   --
   IF   l_message  IS NOT  NULL
   THEN 
	    zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'ERROR : zb500k01.init_c02_parameters_bkz('|| l_c02_init_date_offset ||');' || l_message, 'E' );
        DBMS_OUTPUT.PUT_LINE('ERROR : zb500k01.init_c02_parameters_bkz('|| l_c02_init_date_offset ||')');
        RAISE e_RC;
   END  IF;
   --
   COMMIT;

			-- Update status to FIN for the trans_dat
			l_nr_multi_msg := zb480k01.update_nr_days_init_status(l_starting_date, l_trans_dat, 'BBXD', 'FIN', 'RUN', 'FIN');

			if l_nr_multi_msg is not null then
				zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'Unable to update status to FIN for trans_dat : ' || l_trans_dat || '; ' || SQLCODE || '--' || SQLERRM  , 'E' );
				DBMS_OUTPUT.PUT_LINE('ERROR : Unable to update status to FIN for trans_dat : ' || l_trans_dat || SQLCODE || '--' || SQLERRM );
			end if;
	
	commit;

<<endjob>>
zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'END nightrun Job for BBXD : ' || l_trans_dat, 'I' );

   --
   -- #2 end   

EXCEPTION 
	WHEN e_RC THEN
      --
		l_message := SQLERRM;
		zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'Error nightrun Job; ' || l_message || '; ' || sqlcode || '--'||sqlerrm , 'E' );
		DBMS_OUTPUT.PUT_LINE('ERROR : ' || l_message);

			-- Update status to ERR for the trans_dat
			l_nr_multi_msg := zb480k01.update_nr_days_init_status(l_starting_date, l_trans_dat, 'BBXD', 'FIN', NULL, 'ERR');
			if l_nr_multi_msg is not null then
				zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'Unable to update status to ERR for trans_dat : ' || l_trans_dat || '; ' || SQLCODE || '--' || SQLERRM  , 'E' );
				DBMS_OUTPUT.PUT_LINE('ERROR : Unable to update status to ERR for trans_dat : ' || l_trans_dat || SQLCODE || '--' || SQLERRM );
			end if;

      RAISE_APPLICATION_ERROR( -20001,'Message: ' || l_message );
      --
	WHEN OTHERS THEN
      --
		l_message := SQLERRM;
		zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'Error nightrun Job; ' || l_message || '; ' || sqlcode || '--'||sqlerrm , 'E' );
		DBMS_OUTPUT.PUT_LINE('ERROR : ' || l_message);

				-- Update status to ERR for the trans_dat
				l_nr_multi_msg := zb480k01.update_nr_days_init_status(l_starting_date, l_trans_dat, 'BBXD', 'FIN', NULL, 'ERR');
			if l_nr_multi_msg is not null then
				zb010k01.log_msg( 'NIGHT_JOB_BBXD', 'Unable to update status to ERR for trans_dat : ' || l_trans_dat || '; ' || SQLCODE || '--' || SQLERRM  , 'E' );
				DBMS_OUTPUT.PUT_LINE('ERROR : Unable to update status to ERR for trans_dat : ' || l_trans_dat || SQLCODE || '--' || SQLERRM );
			end if;

		RAISE_APPLICATION_ERROR( -20001,'Message: ' || l_message );
      --
END;
/

EXIT
