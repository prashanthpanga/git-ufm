PROMPT Creating view "ZB_TOTAL_ORDER_AMOUNT_VIEW"

CREATE OR REPLACE FORCE VIEW ZB_TOTAL_ORDER_AMOUNT_VIEW (LIEF_NR, NAME, LAGER_NR, AMOUNT, KG, STK, BESTELL_DAT, LIEFER_DAT, EKSG)
AS
  SELECT lief_nr ,
    name ,
    lager_nr ,
    SUM(total_amount) AS amount,
    SUM(KG)           AS KG ,
    SUM(STK)          AS STK ,
    bestell_dat ,
    liefer_dat ,
    eksg
  FROM
    (
	SELECT   ordertype.lief_nr AS lief_nr, li.match_name AS NAME,
			 ordertype.lager_lief_nr AS lager_nr,
			 SUM
			  (  (  NVL (orderdistr.akt_menge_1, 0)
				  + NVL (orderdistr.akt_menge_2, 0)
				  + NVL (orderdistr.akt_menge_3, 0)
				  + NVL (orderdistr.akt_menge_4, 0)
				 )
			   * DECODE
				  ((SELECT MAX (NVL (ek_preis_eur, 0))
					  FROM zb_lief_bestellung
					 WHERE tid = orderdistr.tid_lief
					   AND projektartikel_xd_id = orderdistr.projektartikel_xd_id),
				   0, (SELECT preis.stgrp_eur
						 FROM ma_var_lief_dat preis
						WHERE preis.art_nr = orderdistr.art_nr
						  AND preis.var = orderdistr.var
						  AND preis.lief_nr = ordertype.lief_nr
						  AND zb300k01.getselectiondate
								 (orderbase.bestell_dat,
								  orderbase.liefer_dat,
								  zb150k01.get_delivery_day_dc (orderbase.liefer_dat),
								  orderbase.lief_nr,
								  orderbase.bestell_typ
								 ) BETWEEN preis.gueltig_ab AND preis.gueltig_bis),
				   (SELECT MAX (NVL (ek_preis_eur, 0))
					  FROM zb_lief_bestellung
					 WHERE tid = ordertype.tid
					   AND projektartikel_xd_id = orderdistr.projektartikel_xd_id)
				  )
			  ) AS total_amount,
			 SUM (DECODE (art.inh_ek_inh_vk_sl,
						  1, (  NVL (orderdistr.akt_menge_1, 0)
							  + NVL (orderdistr.akt_menge_2, 0)
							  + NVL (orderdistr.akt_menge_3, 0)
							  + NVL (orderdistr.akt_menge_4, 0)
						   )
						 )
				 ) AS kg,
			 SUM (DECODE (art.inh_ek_inh_vk_sl,
						  0, (  NVL (orderdistr.akt_menge_1, 0)
							  + NVL (orderdistr.akt_menge_2, 0)
							  + NVL (orderdistr.akt_menge_3, 0)
							  + NVL (orderdistr.akt_menge_4, 0)
						   )
						 )
				 ) AS stk,
			 orderbase.bestell_dat bestell_dat,
			 zb150k01.get_delivery_day_dc ((orderbase.liefer_dat)) liefer_dat,
			 eksg.eksg
		FROM zb_bestellung orderbase,
			 zb_bkz_verteilung orderdistr,
			 zb_bestellung ordertype,
			 li_lieferant li,
			 ma_ww_dat art,
			 zb_eksg_xd eksg,
			 zb_projekte_xd proj
	   WHERE 1 = 1
		 AND orderbase.bestell_typ IN ('BBST', 'RUST')
		 AND orderbase.tid = orderdistr.tid
		 AND ordertype.tid = orderdistr.tid_lief
		 AND li.lief_nr = ordertype.lief_nr
		 AND orderdistr.art_nr = art.art_nr
		 AND eksg.eksg = art.urb_eksg
		 AND orderbase.bestell_dat BETWEEN art.gueltig_ab AND art.gueltig_bis
		 AND proj.projekt_xd_id = ordertype.projekt_xd_id
		 AND orderbase.bestell_dat BETWEEN proj.zeitr_von AND proj.zeitr_bis
		 AND proj.eksg_xd_id = eksg.eksg_xd_id
		 AND (   NVL (orderdistr.akt_menge_1, 0) > 0
			  OR NVL (orderdistr.akt_menge_2, 0) > 0
			  OR NVL (orderdistr.akt_menge_3, 0) > 0
			  OR NVL (orderdistr.akt_menge_4, 0) > 0
			 )
	GROUP BY ordertype.lief_nr,
			 li.match_name,
			 ordertype.lager_lief_nr,
			 orderbase.bestell_dat,
			 orderbase.liefer_dat,
			 eksg.eksg
    UNION ALL
     SELECT vorbest.lief_nr                                                         AS lief_nr ,
      li.match_name                                                                AS name ,
      VORBEST.LAGER_LIEF_NR                                                        AS LAGER_NR ,
      SUM(NVL(vorbestart.bestell_menge, 0) * vorbestart.ek_preis_eur)              AS total_amount ,
      SUM(DECODE(art.inh_ek_inh_vk_sl, 1, NVL(vorbestart.bestell_menge, 0), NULL)) AS KG ,
      SUM(DECODE(ART.INH_EK_INH_VK_SL, 0, NVL(VORBESTART.bestell_MENGE, 0)))       AS STK ,
      vorbest.bestell_dat, --vorbest.vorbest_dat ,
      VORBEST.LIEFER_DAT LIEFER_DAT ,
      EKSG.EKSG EKSG
    FROM ZB_BESTELLUNG VORBEST ,
      ZB_LIEF_BESTELLUNG VORBESTART ,
      zb_projektartikel_xd projart ,
      zb_projekte_xd proj ,
      zb_eksg_xd eksg ,
      li_lieferant li ,
      ma_ww_dat art ,
      MA_VAR_GEBI_LIEF A
    WHERE 1 = 1
    AND VORBEST.BESTELL_TYP = 'STOC'
    and vorbest.tid = vorbestart.tid 
    AND vorbestart.projektartikel_xd_id = projart.projektartikel_xd_id
    AND projart.projekt_xd_id           = proj.projekt_xd_id
    AND PROJ.EKSG_XD_ID                 = EKSG.EKSG_XD_ID
    AND a.art_nr                        = projart.art_nr
    AND a.var                           = projart.var
    AND a.gebi_nr                       = projart.gebi_nr
    AND a.lief_nr                       = vorbest.lief_nr
    AND art.art_nr                      = projart.art_nr
    AND TRUNC(vorbest.LIEFER_DAT) BETWEEN ART.GUELTIG_AB AND ART.GUELTIG_BIS
    AND TRUNC(vorbest.LIEFER_DAT) BETWEEN proj.zeitr_von AND proj.zeitr_bis
    AND TRUNC(vorbest.LIEFER_DAT) BETWEEN projart.gueltig_ab AND projart.gueltig_bis
    AND ART.URB_EKSG                     = EKSG.EKSG -- EKSG
    AND vorbest.lief_nr                  = li.lief_nr
    AND NVL(VORBESTART.BESTELL_MENGE, 0) > 0
    GROUP BY VORBEST.LIEF_NR, LI.MATCH_NAME, VORBEST.LAGER_LIEF_NR, VORBEST.BESTELL_DAT, VORBEST.LIEFER_DAT, EKSG.EKSG
    )
  GROUP BY lief_nr,
    name ,
    lager_nr ,
    bestell_dat ,
    liefer_dat ,
    EKSG
  ORDER BY AMOUNT
/