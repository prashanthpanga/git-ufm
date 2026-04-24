PROMPT Creating View 'ZB_RT_BKZ2_VIEW'

CREATE OR REPLACE VIEW zb_rt_bkz2_view
AS
 SELECT *
   FROM rt_bkz2 a
  WHERE 1 = 1
    AND a.hier_lfd NOT IN (SELECT zbm.hier_lfd
                             FROM zb_bkz_maintenance zbm
                            WHERE is_closed = 1 and trunc(sysdate) between gueltig_ab and gueltig_bis)
    AND NOT EXISTS (
         SELECT 1
           FROM rt_bkz_sonderprozesse
          WHERE hier_lfd = a.hier_lfd
            AND sonderprozess_id IN (3, 9, 10)
            AND TRUNC (SYSDATE) BETWEEN gueltig_ab AND gueltig_bis);

/

CREATE OR REPLACE PUBLIC SYNONYM ZB_RT_BKZ2_VIEW FOR ZB_RT_BKZ2_VIEW

/

