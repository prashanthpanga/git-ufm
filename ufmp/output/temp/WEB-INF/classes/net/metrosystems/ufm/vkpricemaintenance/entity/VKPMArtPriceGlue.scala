package net.metrosystems.ufm.vkpricemaintenance.entity

object VKPMArtPriceGlue {
 
  /*Based on MDLS Price
   * check off 
   * ufmArtAVBPQuery execute
   * 
   *  */
  def ufmArtAVBPQuery(filterEnty: VKPMFilterEntity) = {
    
    """
     select art_nr, var, gebi_nr, lager_lief_nr ,sum( avbp) avbp, sum(weightratio) weightratio, sum(avbp)*sum(weightratio) av_nnek ,vk_gebi_nr
   from ( select DISTINCT art_nr, var, gebi_nr, lager_lief_nr, 
                 SUM (NVL (av_bp,0)) OVER (PARTITION BY art_nr, var, gebi_nr, lager_lief_nr  ) / COUNT(art_nr||var||gebi_nr||lager_lief_nr ) OVER (PARTITION BY  art_nr, var, gebi_nr, lager_lief_nr )  avbp,
                 SUM (NVL (weightratio,0)) OVER (PARTITION BY art_nr, var, gebi_nr, lager_lief_nr  ) / COUNT(art_nr||var||gebi_nr||lager_lief_nr ) OVER (PARTITION BY  art_nr, var, gebi_nr, lager_lief_nr) weightratio
                 ,vk_gebi_nr
            from (SELECT DISTINCT art_nr, var, gebi_nr, lager_lief_nr,
                         to_char( SUM (pqty) OVER (PARTITION BY art_nr, var, gebi_nr, lager_lief_nr) / qty,'999990D9999') av_bp,typ,weightratio,vk_gebi_nr
                    FROM (SELECT zlb.art_nr, zlb.var, zlb.gebi_nr, stoc.lager_lief_nr,
                                 SUM (NVL (liefer_menge, bestell_menge)) OVER (PARTITION BY zlb.art_nr, zlb.var, zlb.gebi_nr, stoc.lager_lief_nr) qty,
                                 SUM (NVL (liefer_menge, bestell_menge)) OVER (PARTITION BY zlb.art_nr, zlb.var, zlb.gebi_nr, stoc.lager_lief_nr, stoc.bestell_nr) * NVL (ek_preis_eur, art.stgrp_eur) pqty, 'CS' as typ,
                                 round(( sum( art.nnek * (NVL (liefer_menge, bestell_menge))) OVER (PARTITION BY zlb.art_nr, zlb.var, zlb.gebi_nr, stoc.lager_lief_nr))
                                /(SUM (NVL (liefer_menge, bestell_menge)) OVER (PARTITION BY zlb.art_nr, zlb.var, zlb.gebi_nr, stoc.lager_lief_nr)),4) as weightratio
                                
                                ,vk_gebi_nr
                    FROM zb_bestellung stoc,
                         zb_lief_bestellung zlb,
                         zb_temp_artvargebi_xd art
                   WHERE 1 = 1
                     AND stoc.eksg_xd_id =? 
                     AND stoc.tid = zlb.tid                      --- price link
                     AND stoc.liefer_dat <= TRUNC (SYSDATE)
                     AND stoc.bestell_typ = 'STOC'
                     and zlb.artikel_status in ('EXP','GRE')
                     AND NVL (liefer_menge, bestell_menge) > 0
                   """ + filterEnty.getWhereClause4CS + """  
                     AND art.eksg_xd_id = stoc.eksg_xd_id
                     AND art.lief_nr = stoc.lief_nr
                     and trunc(art.bestell_dat) = trunc(stoc.bestell_dat)
                     and art.bestell_typ = stoc.bestell_typ
                     and art.projektartikel_xd_id = zlb.projektartikel_xd_id
                     and art.projekt_xd_id = stoc.projekt_xd_id)
  WHERE 1 = 1

UNION

--BBXD query for today as delivery
          SELECT DISTINCT art_nr, var, gebi_nr, lager_lief_nr, to_char( pqty / qty,'999990D9999') ,typ,weightratio,vk_gebi_nr
            FROM (SELECT zbv.art_nr, zbv.var, zbv.gebi_nr, dist.lager_lief_nr,
                         SUM (NVL (wa_menge, akt_menge_1)) OVER (PARTITION BY zbv.art_nr, zbv.var, zbv.gebi_nr, dist.lager_lief_nr)  qty,
                         SUM (NVL (wa_menge, akt_menge_1)) OVER (PARTITION BY zbv.art_nr, zbv.var, zbv.gebi_nr, dist.lager_lief_nr) * NVL (ek_preis_eur, art.stgrp_eur) pqty,'BBXD' as typ
                         ,round(( sum(art.nnek * (NVL (wa_menge, akt_menge_1))) OVER (PARTITION BY zlb.art_nr, zlb.var, zlb.gebi_nr, stoc.lager_lief_nr))
                         /(SUM (NVL (wa_menge, akt_menge_1)) OVER (PARTITION BY zlb.art_nr, zlb.var, zlb.gebi_nr, stoc.lager_lief_nr)),4) as weightratio
                         ,vk_gebi_nr
                    FROM zb_bestellung stoc,
                         zb_bestellung dist,
                         zb_bkz_verteilung zbv,
                         zb_lief_bestellung zlb,
                         zb_temp_artvargebi_xd art
                   WHERE 1 = 1
                     AND stoc.eksg_xd_id =? 
                     AND stoc.eksg_xd_id = dist.eksg_xd_id
                     AND dist.tid = zbv.tid
                     AND stoc.tid = zbv.tid_lief
                     AND stoc.tid = zlb.tid
                     AND dist.liefer_dat = TRUNC (SYSDATE)
                     AND zbv.tid_lief = zlb.tid
                     AND zbv.projektartikel_xd_id = zlb.projektartikel_xd_id
                     AND NVL (wa_menge, akt_menge_1) > 0
                     AND stoc.bestell_typ IN ('BBSU', 'RUSU')
                     AND zbv.status_export_mdls = 'EXP'
                    """ + filterEnty.getWhereClause4BBXD + """ 
                     AND art.eksg_xd_id = stoc.eksg_xd_id
                     AND art.lief_nr = stoc.lief_nr
                     AND trunc(art.bestell_dat) = trunc(stoc.bestell_dat)
                     AND art.bestell_typ = stoc.bestell_typ
                     AND art.projektartikel_xd_id = zlb.projektartikel_xd_id
                     AND art.projekt_xd_id = stoc.projekt_xd_id
                 )
                 )
        )
group by  art_nr, var, gebi_nr, vk_gebi_nr, lager_lief_nr

      """
    
  }

  /*Based on MDLS Price
   * check on 
   * mdlsArtAVBPQuery execute
   * 
   *  */
  def mdlsArtAVBPQuery(filterEnty: VKPMFilterEntity) = {
    """
      select art_nr, var, gebi_nr, lager_lief_nr,sum( avbp) avbp, sum(weightratio) weightratio, sum( avbp)*sum(weightratio) av_nnek, zb300k01.get_vk_gebi_nr(art_nr, var, gebi_nr, trunc(sysdate)) as vk_gebi_nr
   from  ( select DISTINCT art_nr, var, gebi_nr, lager_lief_nr, SUM (NVL (av_bp,0)) OVER (PARTITION BY art_nr, var, gebi_nr, lager_lief_nr) 
                  /COUNT(art_nr||var||gebi_nr||lager_lief_nr ) OVER (PARTITION BY  art_nr, var, gebi_nr, lager_lief_nr )  avbp
                  ,SUM (NVL (weightratio,0)) OVER (PARTITION BY art_nr, var, gebi_nr, lager_lief_nr  ) 
                  /COUNT(art_nr||var||gebi_nr||lager_lief_nr ) OVER (PARTITION BY  art_nr, var, gebi_nr, lager_lief_nr )  weightratio
             from ( SELECT DISTINCT art_nr, var, gebi_nr, lager_lief_nr, to_char( SUM (pqty) OVER (PARTITION BY art_nr, var, gebi_nr, lager_lief_nr) / qty,'999990D9999') av_bp, typ, weightratio
                      FROM (SELECT bestell_menge, nvl(leist_verg_eur/gebi,0.01), art_nr, var, gebi_nr, lager_lief_nr,
                                   SUM (NVL (liefer_menge, bestell_menge)) OVER (PARTITION BY art_nr, var, gebi_nr, lager_lief_nr)qty,
                                   SUM (NVL (liefer_menge, bestell_menge)) OVER (PARTITION BY art_nr, var, gebi_nr, lager_lief_nr, bestell_nr) * nvl(leist_verg_eur/gebi,0.01)  pqty, 'CS' as typ, 1 as weightratio
                              from (select rank()  OVER (PARTITION BY ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr order by nvl(ma.hier_lfd,0) desc ) rn, nvl(leist_verg_eur+0.01,0.01) leist_verg_eur ,remqty.* 
                                      from ( SELECT zlb.*,lager_lief_nr,bestell_dat,lief_nr,mg.gebi
                                               FROM zb_lief_bestellung zlb ,zb_bestellung stoc ,ma_gebinde mg 
                                              where 1=1
                                                and  stoc.eksg_xd_id = ?
                                                AND stoc.tid = zlb.tid                      --- price link
                                                AND stoc.liefer_dat <= TRUNC (SYSDATE-1)
                                                AND stoc.bestell_typ IN ('STOC')
                                                and zlb.artikel_status in ('EXP','GRE')
                                                AND NVL (liefer_menge, bestell_menge) > 0
                                                and mg.art_nr=zlb.art_nr
                                                and mg.gebi_nr=zlb.gebi_nr
                                                """ + filterEnty.getWhereClause4CS + """ 
                                            ) remqty left outer join  ma_hier_var_ek_geb_l_kond_d ma ON  
                                            ( ma.kond_art=11
                                              and ma.lief_nr = remqty.lager_lief_nr
                                              and ma.art_nr = remqty.art_nr
                                              AND ma.var     = remqty.var
                                              and ma.gebi_nr = remqty.gebi_nr
                                              AND TRUNC (sysdate+1) BETWEEN TRUNC (gueltig_ab) AND TRUNC (gueltig_bis)
                                              and ma.hier_lfd= (case when  ma.hier_lfd= (select hier_lfd from  zb_vl where kz_aktiv=1 and sub_in_hier_lfd is null)
                                              then ma.hier_lfd else 0 end)
                                            )
                                          
                                   )
                             where 1=1
                               and rn=1
                           )
                    UNION
                    --BBXD query for today as delivery
                    SELECT DISTINCT art_nr, var, gebi_nr, lager_lief_nr, to_char( pqty / qty,'999990D9999') ,typ,weightratio
                      FROM (SELECT stoc.tid, zbv.art_nr, zbv.var, zbv.gebi_nr, dist.lager_lief_nr,
                                   SUM (NVL (wa_menge, akt_menge_1)) OVER (PARTITION BY zbv.art_nr, zbv.var, zbv.gebi_nr, dist.lager_lief_nr) qty,
                                   SUM (NVL (wa_menge, akt_menge_1)) OVER (PARTITION BY zbv.art_nr, zbv.var, zbv.gebi_nr, dist.lager_lief_nr) * NVL (ek_preis_eur, art.stgrp_eur) pqty, 'BBXD' as typ,
                                   round(( sum(art.nnek  * (NVL (wa_menge, akt_menge_1))) OVER (PARTITION BY zlb.art_nr, zlb.var, zlb.gebi_nr, stoc.lager_lief_nr))
                                   /(SUM (NVL (wa_menge, akt_menge_1)) OVER (PARTITION BY zlb.art_nr, zlb.var, zlb.gebi_nr, stoc.lager_lief_nr)),4) as weightratio                            
                              FROM zb_bestellung stoc,
                                   zb_bestellung dist,
                                   zb_bkz_verteilung zbv,
                                   zb_lief_bestellung zlb,
                                   zb_temp_artvargebi_xd art
                             WHERE 1 = 1
                               and stoc.eksg_xd_id =?
                               and stoc.eksg_xd_id = dist.eksg_xd_id
                               AND dist.tid = zbv.tid
                               AND stoc.tid = zbv.tid_lief
                               AND stoc.tid = zlb.tid
                               AND dist.liefer_dat = TRUNC (SYSDATE)
                               AND zbv.tid_lief = zlb.tid
                               AND zbv.projektartikel_xd_id = zlb.projektartikel_xd_id
                               AND NVL (wa_menge, akt_menge_1) > 0
                               AND stoc.bestell_typ IN ('BBSU', 'RUSU')
                               and zbv.status_export_mdls in ('EXP')
                               AND art.eksg_xd_id = stoc.eksg_xd_id
                               AND art.lief_nr = stoc.lief_nr
                               and trunc(art.bestell_dat) = trunc(stoc.bestell_dat)
                               and art.bestell_typ = stoc.bestell_typ
                               and art.projektartikel_xd_id = zlb.projektartikel_xd_id
                               and art.projekt_xd_id = stoc.projekt_xd_id
                                  """ + filterEnty.getWhereClause4BBXD + """ 
                           )
                  )
         )
group by  art_nr, var, gebi_nr,  lager_lief_nr

      
      """
  }
}