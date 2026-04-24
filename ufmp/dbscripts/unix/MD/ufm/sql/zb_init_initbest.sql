SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_INIT_INITBEST.SQL
 *   Autor:        P. Melzener (Comet-Software-Beratung)
 *   Version   :   1.0.000
 *   Aufgabe:      Start der Vorbereitung (Initialisierung) des Nightrun
 *
 *   Parameter   : 1. Hier_LFD der VL        ( NULL=alle oder z.B. DE-MCC = 2711)
 *                 2. Bestelltag             ( NULL oder DD.MM.YYYY )
 *                 3. OffSet zum Bestelltag  ( NULL oder numerischer Wert)
 *
 *   Ausgabewert : keine
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     12.05.2010  PMe     Erstellt
 * ==============================================================================
 */

DECLARE
  --
  l_hier_lfd_vl   NUMBER;
  l_trans_dat     DATE;
  l_dateoffset    NUMBER;
  --
  l_char          VARCHAR2(100);
  --
  l_message		    VARCHAR2(2000);
  --
  e_RC            EXCEPTION;
  --
  -- get all HIER_LFD_VL
  --
  
  l_getdates  varchar2(2000);
  CURSOR  c_vl
  IS
          SELECT hier_lfd
            FROM ZB_VL
           WHERE kz_aktiv = 1
		   AND sub_in_hier_lfd is null
  ;
  --

   l_starting_date date;
   L_NR_MULTI_DAYS varchar2(2);
   l_nr_multi_msg  varchar2(2000);

BEGIN

zb010k01.log_msg( 'NIGHT_INIT_JOB', 'Start nightrun Job ' , 'I' );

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

   	l_nr_multi_days := c02k01.c02p01_get_par_c ('ZB','NR_MULTIPLE_DAYS','N');

		l_message := NULL;
		l_message := zb480k01.get_nr_runnabledays(l_starting_date, l_dateoffset, l_nr_multi_days);
		if l_message is not null then
		   DBMS_OUTPUT.PUT_LINE('ERROR : zb480k01.get_nr_runnabledays : ' || l_message);
		end if;

		-- Fetch trans_dat
		l_trans_dat:= zb480k01.get_nr_init_run_date(l_starting_date,'INIT','NEW',NULL,NULL);
		DBMS_OUTPUT.PUT_LINE('TRANS_DAT :'|| l_trans_dat);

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
       l_dateoffset := l_char ;
    end if ;

     		DBMS_OUTPUT.PUT_LINE('TRANS_DAT :'|| l_trans_dat);
		-- Update status to RUN for the trans_dat
		l_nr_multi_msg := zb480k01.update_nr_days_init_status(l_starting_date, l_trans_dat, 'INIT', NULL, NULL, 'RUN');

	IF l_nr_multi_days = 'J' then -- NR for multiple days parameter is 'J' then get the trans_date from nr_status table

	l_message := NULL;
       --
	-- If job is running for day 2 then it should Wait for finish day 1
   zb010k01.log_msg( 'NIGHT_INIT_JOB', 'NR Wait start for bestell_dat: ' || l_trans_dat, 'I' );
	zb480k01.nr_wait4day2;
   zb010k01.log_msg( 'NIGHT_INIT_JOB', 'NR Wait End for bestell_dat: ' || l_trans_dat, 'I' );

	 END IF;

	-- delete existing transaction data for the run date
	-- Delete should be after Wait logic, because job getting locked with 2nd day job
	l_message := zb480k01.delete_trans_data(l_trans_dat);
	
       --
       IF  l_message  IS NOT  NULL
       THEN
           DBMS_OUTPUT.PUT_LINE('ERROR : zb480k01.delete_trans_data for ' || l_trans_dat);
           RAISE e_RC;
       END IF;
       --
       COMMIT;


	zb010k01.log_msg( 'NIGHT_INIT_JOB', 'l_trans_dat = ' || l_trans_dat , 'I' );

   --
   -- -----------------------------------------------------------------------
   -- Start Verarbeitung fuer eingegebene HIER_LFD_VL
   -- -----------------------------------------------------------------------
   --
if l_trans_dat is not null then

   IF  l_hier_lfd_vl IS NOT NULL
   THEN
       --
       -- Start Init SUBSYS_ART_NR
       --
       l_message := NULL;
       --
        l_message := ZB450K01.INIT_SUBSYS_ART_NR( l_hier_lfd_vl, l_trans_dat, l_dateoffset );
       --
       IF  l_message  IS NOT  NULL
       THEN
		   zb010k01.log_msg( 'NIGHT_INIT_JOB', 'ERROR : ZB450K01.INIT_SUBSYS_ART_NR for : ' || l_trans_dat || ';--' || l_message, 'E' );
		   DBMS_OUTPUT.PUT_LINE('ERROR : ZB450K01.INIT_SUBSYS_ART_NR; ' || l_message );
           RAISE e_RC;
       END IF;
       --
       COMMIT;
       --
       -- Start Init OrderDate
       --
       l_message := NULL;
       --
       l_message := ZB450K01.INIT_LIEFERDAT( l_hier_lfd_vl, l_trans_dat, l_dateoffset );
	   --
       IF  l_message  IS NOT  NULL
       THEN
		   zb010k01.log_msg( 'NIGHT_INIT_JOB', 'ERROR : ZB450K01.INIT_LIEFERDAT for : ' || l_trans_dat || ';--' || l_message, 'E' );
		   DBMS_OUTPUT.PUT_LINE('ERROR : ZB450K01.INIT_LIEFERDAT; ' || l_message );
           RAISE e_RC;
       END IF;
       --
       COMMIT;
       --
       -- Start Init Supplier
       --
       l_message := NULL;
       --
       l_message := ZB450K01.INIT_LIEFERANT( l_hier_lfd_vl, l_trans_dat, l_dateoffset );
       --
       IF  l_message  IS NOT  NULL
       THEN
		   zb010k01.log_msg( 'NIGHT_INIT_JOB', 'ERROR : ZB450K01.INIT_LIEFERANT for : ' || l_trans_dat || ';--' || l_message, 'E' );
		   DBMS_OUTPUT.PUT_LINE('ERROR : ZB450K01.INIT_LIEFERANT; ' || l_message );
           RAISE e_RC;
       END IF;
       --
       COMMIT;
   --
   -- -----------------------------------------------------------------------
   -- Start Verarbeitung fuer alle aktiven HIER_LFD_VL
   -- -----------------------------------------------------------------------
   --
   ELSE
       FOR r_in IN c_vl
       LOOP
           --
           -- Start Init SUBSYS_ART_NR
           --
           l_message := NULL;
           --
           l_message := ZB450K01.INIT_SUBSYS_ART_NR( r_in.hier_lfd, l_trans_dat, l_dateoffset );
           --
           IF  l_message  IS NOT  NULL
           THEN
			   zb010k01.log_msg( 'NIGHT_INIT_JOB', 'ERROR : ZB450K01.INIT_SUBSYS_ART_NR for : ' || l_trans_dat || ';--' || l_message, 'E' );
			   DBMS_OUTPUT.PUT_LINE('ERROR : ZB450K01.INIT_SUBSYS_ART_NR; ' || l_message );
               RAISE e_RC;
           END IF;
           --
           COMMIT;
           --
           -- Start Init OrderDate
           --
           l_message := NULL;
           --
           l_message := ZB450K01.INIT_LIEFERDAT( r_in.hier_lfd, l_trans_dat, l_dateoffset );
           IF  l_message  IS NOT  NULL
           THEN
			   zb010k01.log_msg( 'NIGHT_INIT_JOB', 'ERROR : ZB450K01.INIT_LIEFERDAT for : ' || l_trans_dat || ';--' || l_message, 'E' );
			   DBMS_OUTPUT.PUT_LINE('ERROR : ZB450K01.INIT_LIEFERDAT; ' || l_message );
               RAISE e_RC;
           END IF;
           --
           COMMIT;
           --
           -- Start Init Supplier
           --
           l_message := NULL;
           --
           l_message := ZB450K01.INIT_LIEFERANT( r_in.hier_lfd, l_trans_dat, l_dateoffset );
           --
           IF  l_message  IS NOT  NULL
           THEN
			   zb010k01.log_msg( 'NIGHT_INIT_JOB', 'ERROR : ZB450K01.INIT_LIEFERANT for : ' || l_trans_dat || ';--' || l_message, 'E' );
			   DBMS_OUTPUT.PUT_LINE('ERROR : ZB450K01.INIT_LIEFERANT; ' || l_message );
               RAISE e_RC;
           END IF;
           --
           COMMIT;      
       END LOOP;
   END IF;

   if l_message is null then

			-- Update status to FIN for the trans_dat
			l_nr_multi_msg := zb480k01.update_nr_days_init_status(l_starting_date, l_trans_dat, 'INIT', NULL, NULL, 'FIN');

	END IF;

else
	zb010k01.log_msg( 'NIGHT_INIT_JOB', 'Trans_dat is null ', 'I' );
end if;

zb010k01.log_msg( 'NIGHT_INIT_JOB', 'End nightrun Job for : ' || l_trans_dat, 'I' );
   --

EXCEPTION 
   WHEN e_RC THEN
      --
	  l_message := SQLERRM;
	  zb010k01.log_msg( 'NIGHT_INIT_JOB', 'Error nightrun Job for : ' || l_trans_dat || ';--' || l_message || '; ' || sqlcode || '--'||sqlerrm , 'E' );
      DBMS_OUTPUT.PUT_LINE('ERROR :  ' || l_message );

		-- Update status to FIN for the trans_dat
		l_nr_multi_msg := zb480k01.update_nr_days_init_status(l_starting_date, l_trans_dat, 'INIT', NULL, NULL, 'ERR');

      RAISE_APPLICATION_ERROR( -20001,'Message: ' || l_message );
      --
   WHEN OTHERS THEN
      --
	  l_message := SQLERRM;
	  zb010k01.log_msg( 'NIGHT_INIT_JOB', 'Error nightrun Job for : ' || l_trans_dat || ';--' || l_message || '; ' || sqlcode || '--'||sqlerrm , 'E' );
      DBMS_OUTPUT.PUT_LINE('ERROR : ' || l_message);

		-- Update status to FIN for the trans_dat
		l_nr_multi_msg := zb480k01.update_nr_days_init_status(l_starting_date, l_trans_dat, 'INIT', NULL, NULL, 'ERR');

      RAISE_APPLICATION_ERROR( -20001,'Message: ' || l_message );
      --
END;
/

EXIT
