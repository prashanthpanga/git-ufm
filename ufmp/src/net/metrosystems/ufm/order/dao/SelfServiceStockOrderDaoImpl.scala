package net.metrosystems.ufm.order.dao

import org.springframework.beans.factory.annotation.Autowired
import net.metrosystems.ufm.common.masterdata._
import net.metrosystems.base.util._
import org.springframework.scala.jdbc.core.JdbcTemplate
import javax.sql.DataSource
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.util.UFMLogger._
import org.springframework.stereotype.Repository
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import java.sql.ResultSet
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFlatEntity
import java.sql.PreparedStatement
import java.sql.SQLException
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import java.util.Date
import net.metrosystems.base.web._
import java.sql.Connection
import java.sql._
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import net.metrosystems.ufm.common.util.ArticleAdditionalInfoUtil
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderStoreEntity
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import java.util.Calendar

object SelfServiceStockOrderDaoImpl {
  
  lazy val dcList = RootApp.proxyMD.getDCInfoMap()
  
  private def getDayColumn(): String = {
    Calendar.getInstance().get(Calendar.DAY_OF_WEEK) match {
      case Calendar.MONDAY => "LIEFERZEIT1_MO"
      case Calendar.TUESDAY => "LIEFERZEIT1_DI"
      case Calendar.WEDNESDAY => "LIEFERZEIT1_MI"
      case Calendar.THURSDAY => "LIEFERZEIT1_DO"
      case Calendar.FRIDAY => "LIEFERZEIT1_FR"
      case Calendar.SATURDAY => "LIEFERZEIT1_SA"
      case Calendar.SUNDAY => "LIEFERZEIT1_SO"
    }
  }

  /* Query to get the TID of ZB_BESTELLUNG table*/
  val QUERY_FOR_TID = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"
 
  val sqlToFetchProjVlXdId = """
	    select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
		where b.PROJEKT_XD_ID = ?
		and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
		and b.status != '""" + STATUS_CLO + """'
	  """
   val QUERY_FOR_STEURUNG = """
	  insert into ZB_T_EXPORT_STEUERUNG_XD(
    						T_EXPORT_STEUERUNG_XD_ID, 	-- NUMBER(19,0) NOT NULL ENABLE,
    					  	EXP_TYP,                  		-- NUMBER(2,0) NOT NULL ENABLE,
    					  	PROJECT_XD_ID,            		-- NUMBER(19,0) NOT NULL ENABLE,
    					  	BESTELL_DAT, 					-- DATE NOT NULL ENABLE,
    						LIEFER_DAT, 					-- DATE NOT NULL ENABLE,
    						VL_HIER_LFD,          			-- NUMBER(7,0) NOT NULL ENABLE,
    						ERSTE_ZWEITE_LIEF_KZ,		  	-- NUMBER(1,0) NOT NULL ENABLE,
    						MARKT_HIER_LFD,       			-- NUMBER(7,0),
    						STATUS,		                	-- NUMBER(1,0) NOT NULL ENABLE,
    						ERST_PERS_NR,		          	-- VARCHAR2(12 CHAR) NOT NULL ENABLE,
    						ERST_DAT,						-- DATE NOT NULL ENABLE,
    						AEND_PERS_NR,					-- VARCHAR2(12 CHAR) NOT NULL ENABLE,
    						LETZ_AEND_DAT,					-- DATE NOT NULL ENABLE,
    						EKSG,						    -- NUMBER(3,0) DEFAULT 0 NOT NULL ENABLE,
    						LIEF_NR,						-- NUMBER(5,0) DEFAULT 0 NOT NULL ENABLE,
    						LAGER_LIEF_NR,					-- NUMBER(5,0) DEFAULT 0 NOT NULL ENABLE,
    						EXP_NR					        -- NUMBER(10,0),                                                               
    			) values(
						 HB6_SEQ01.nextval
	  					,19						--10/11 MDLS/Store		
	  					,?						-- PROJECT_XD_ID		1
	  					,trunc(sysdate)				-- BESTELL_DAT			
	  					,?						-- LIEFER_DAT			2
	  					,?						-- VL_HIER_LFD			3
	  					,0						-- ERSTE_ZWEITE_LIEF_KZ	
	  					,null					-- MARKT_HIER_LFD		
	  					,1 						-- STATUS  (1)			
	  					,?						-- ERST_PERS_NR			4
	  					,sysdate				-- ERST_DAT				
	  					,?						-- AEND_PERS_NR			5
	  					,sysdate				-- LETZ_AEND_DAT		
	  					,?						-- EKSG					6
	  					,0						-- LIEF_NR				
	  					,?						-- LAGER_LIEF_NR		7
	  					,null					-- EXP_NR				
    					)         
	  """


  ///  ------------SQL QUERIES----------////
  /* Query to insert a new SSSO record into zb_bestellung. */
  val QUERY_FOR_DISTRIBUTION_HEADER_TAB = """
                  insert into ZB_BESTELLUNG(
                      TID,                                                               
                      BESTELL_NR,                                                                      
                      BESTELL_TYP,                                                                     
                      BESTELL_DAT ,                                                                    
                      LIEFER_DAT,                                                                      
                      ERSTE_ZWEITE_LIEF_KZ,                                                            
                      LIEF_NR,                                                                         
                      LAGER_LIEF_NR,                                                                   
                      STATUS ,                                                                         
                      BESTELL_STATUS ,                                                                 
                      BESTELL_ART,                                                                     
                      EKSG_XD_ID ,                                                                     
                      PROJEKT_XD_ID,                                                                   
                      PROJEKT_VL_XD_ID  ,                                                              
                      HIER_LFD   ,                                                                     
                      HIER_LFD_VL  ,                                                                   
                      ZEITPUNKT_MARKT_IMPORT,                                                          
                      LIEFER_DAT_NAECHST,                                                              
                      LIEF_DAT_NAECHST_MARKT_ABW ,                                                     
                      FAX_STATUS ,                                                                     
                      KOMMENTAR ,                                                                       
                      ERST_PERS_NR ,                                                                   
                      ERST_DAT   ,                                                                     
                      AEND_PERS_NR ,                                                                   
                      LETZ_AEND_DAT,
                    LIEFER_DAT_LETZT
                  ) values(
                   ?         						--  TID          				1
                    ,null       					--  BESTELL_NR
                    ,'""" + SSSO_TYP + """'     	--  BESTELL_TYP
                    ,trunc(sysdate)					--  BESTELL_DAT  				
                    ,?             					--  LIEFER_DAT   				2
                    ,1           					--  ERSTE_ZWEITE_LIEF_KZ
                    ,null          					--  LIEF_NR
                    ,?            			 		--  LAGER_LIEF_NR    			3
                    ,'""" + STATUS_INITIAL + """'   --  STATUS
                    ,null       					--  BESTELL_STATUS
                    ,null       					--  BESTELL_ART
                    ,?	       						--  EKSG_XD_ID					4
                    ,?       						--  PROJEKT_XD_ID				5
                    ,?       					--  PROJEKT_VL_XD_ID				6
                    ,?          					--  HIER_LFD    (store id) 		7
                    ,?          					--  HIER_LFD_VL					8
                    ,null       					--  ZEITPUNKT_MARKT_IMPORT                                             
                    ,null       					--  LIEFER_DAT_NAECHST                                                 
                    ,null       					--  LIEF_DAT_NAECHST_MARKT_ABW                                         
                    ,null       					--  FAX_STATUS                                                         
                    ,null       					--  KOMMENTAR                                                          
                    ,?          					--  ERST_PERS_NR  				9
                    ,?          					--  ERST_DAT      				10
                    ,?          					--  AEND_PERS_NR  				11
                    ,?          					--  LETZ_AEND_DAT 				12
                    ,null          					--  LIEFER_DAT_LETZT 			
                    )
                        """

  /**
   * Query to insert a new SSSO record into ZB_BKZ_VERTEILUNG.
   */
  val QUERY_FOR_DISTRIBUTION_CHILD_TAB = """
            insert into ZB_BKZ_VERTEILUNG 
                        ( 
                        TID                            
                        ,TID_LIEF                       
                        ,ART_NR                         
                        ,VAR                            
                        ,GEBI_NR                        
                        ,SUBSYS_ART_NR                  
                        ,SOLL_MENGE_1                   
                        ,SOLL_MENGE_2                   
                        ,SOLL_MENGE_3                   
                        ,SOLL_MENGE_4                   
                        ,AKT_MENGE_1                    
                        ,AKT_MENGE_2                    
                        ,AKT_MENGE_3                    
                        ,AKT_MENGE_4                    
                        ,LETZTE_GES_MENGE               
                        ,MARKT_BESTELL_POS_1            
                        ,MARKT_BESTELL_POS_2            
                        ,MARKT_BESTELL_POS_3            
                        ,MARKT_BESTELL_POS_4            
                        ,MARKT_BESTELL_NR_1             
                        ,MARKT_BESTELL_NR_2             
                        ,MARKT_BESTELL_NR_3             
                        ,MARKT_BESTELL_NR_4             
                        ,MIAB_MENGE                     
                        ,VIELFACH_KZ                    
                        ,GESPERRT                       
                        ,VERTEIL_KZ                     
                        ,STATUS                         
                        ,EXPORT_NUMMER                  
                        ,STATUS_EXPORT_STORE            
                        ,STATUS_EXPORT_MDLS             
                        ,ERST_PERS_NR                   
                        ,ERST_DAT                       
                        ,AEND_PERS_NR                   
                        ,LETZ_AEND_DAT                  
                        ,PROJEKTARTIKEL_XD_ID           
                        ,BESTELLUNG_ZUGEORDNET          
                        ,WA_MENGE                       
                        ,WA_BOX                         
                        ) 
                    values (
                            ?            		----TID                         1
                           ,?             		----TID_LIEF                    2
                           ,?             		----ART_NR                      3 
                           ,?             		----VAR                         4 
                           ,?             		----GEBI_NR                     5 
                           ,?             		----SUBSYS_ART_NR               6 
                           ,?            		----SOLL_MENGE_1                7
                           ,0             		----SOLL_MENGE_2                  
                           ,0             		----SOLL_MENGE_3                   
                           ,0             		----SOLL_MENGE_4                   
                           ,?              		----AKT_MENGE_1                 8  
                           ,0             		----AKT_MENGE_2                    
                           ,0             		----AKT_MENGE_3                    
                           ,0           		----AKT_MENGE_4                    
                           ,null         		----LETZTE_GES_MENGE               
                           ,0            		----MARKT_BESTELL_POS_1            
                           ,0            		----MARKT_BESTELL_POS_2            
                           ,0             		----MARKT_BESTELL_POS_3            
                           ,0             		----MARKT_BESTELL_POS_4            
                           ,0             		----MARKT_BESTELL_NR_1             
                           ,0             		----MARKT_BESTELL_NR_2             
                           ,0             		----MARKT_BESTELL_NR_3             
                           ,0             		----MARKT_BESTELL_NR_4             
                           ,?             		----MIAB_MENGE                  9 
                           ,?             		----VIELFACH_KZ                 10 
                           ,0             		----GESPERRT                       
                           ,0             		----VERTEIL_KZ                     
                           ,null          		----STATUS                         
                           ,?            		----EXPORT_NUMMER                 11 
                           ,'"""+STATUS_EPR+"""'----STATUS_EXPORT_STORE          
                           ,'"""+STATUS_EPR+"""'----STATUS_EXPORT_MDLS            	 
                           ,?             		----ERST_PERS_NR                12
                           ,sysdate        		----ERST_DAT                     
                           ,?             		----AEND_PERS_NR                13 
                           ,sysdate        		----LETZ_AEND_DAT                
                           ,?             		----PROJEKTARTIKEL_XD_ID  		14
                           ,0             		----BESTELLUNG_ZUGEORDNET         
                           ,null          		----WA_MENGE                       
                           ,null          		----WA_BOX                         
                        )
      """
    
	 val qryToFetchExpNr = """ 
              select  
                 nvl(  max( nvl(EXPORT_NUMMER,0)),0)   as expNr
                
              from  
               zb_bestellung dist 
              ,zb_bkz_verteilung zbv
              where 1                   = 1 
                and  bestell_typ          = '""" + SSSO_TYP + """'
              and dist.tid              = zbv.tid 
                and zbv.projektartikel_xd_id   = ?
                and  zbv.tid_lief               = ?
              and dist.liefer_dat       = ?
                and dist.bestell_dat      = ?
                and ( zbv.status_export_mdls    = ?  OR  zbv.status_export_mdls     = ? )

	"""
    val GET_ARTICLES_WITH_STOCK_QUERY = """
		  SELECT    zlb.art_nr as articleNumber,
                    zlb.var as variantNumber,
                    zlb.gebi_nr as gebiNo,
                    zb.lager_lief_nr as DC,
      				mbb.gebi CBB,
      				mld.uc4_verp_art PT,
      				zpax.PROJEKT_XD_ID assortmentId,
                    zb020k01.get_order_factor(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))  orderFactor,
                    zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))  moq,
                    SUM( DECODE(
                    trunc(zlb.LIEFER_MENGE / 
                    zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))) *
                    zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))
                    , NULL
                    , trunc((zlb.BESTELL_MENGE-zlb.VERTEILTE_MENGE)/
                                zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate)))*
                                    zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))
                    ,trunc((zlb.LIEFER_MENGE- zlb.VERTEILTE_MENGE) / 
                            zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))) *
                                   zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))))
                     
                     AS stock
                FROM zb_lief_bestellung zlb join zb_bestellung zb on zb.tid = zlb.tid, 
                     ma_gebinde mbb, 
                     ma_gebi_log_dat mld, 
                     zb_projektartikel_xd zpax,
                     zb_projekt_art_vl_xd     zpavx
                 WHERE zb.bestell_typ='STOC'
                     and zlb.projektartikel_xd_id = zpax.projektartikel_xd_id
                     and zpax.projektartikel_xd_id=zpavx.projektartikel_xd_id
                     and zb.projekt_vl_xd_id=zpavx.projekt_vl_xd_id
                     and zb.liefer_dat <= sysdate
                     and upper(zlb.artikel_status) = 'GRE' 
      				 AND mbb.art_nr = zlb.art_nr
                     AND mbb.gebi_nr = zlb.gebi_nr
                     AND mbb.kz_ek = 1
      				 AND mld.art_nr = mbb.art_nr
                     AND mld.gebi_nr = mbb.gebi_nr
      				 AND zpax.art_nr = zlb.art_nr
                     AND zpax.var = zlb.var
                     AND zpax.gebi_nr = zlb.gebi_nr
                     and trunc(sysdate) between zpavx.gueltig_ab and zpavx.gueltig_bis
                     AND TRUNC(SYSDATE) BETWEEN zpax.gueltig_ab AND zpax.gueltig_bis
                     AND TRUNC (SYSDATE) BETWEEN mld.gueltig_ab AND mld.gueltig_bis
                     and zb.projekt_vl_xd_id in ( select zpv.projekt_vl_xd_id 
                                                    from zb_projekte_vl_xd zpv, 
                                                         zb_projekte_xd zp ,
                                                         zb_eksg_xd ze
                                                 where  zpv.projekt_xd_id = zp.projekt_xd_id 
                                                      and zp.status != 'CLO'
                                                      and zp.eksg_xd_id = ze.eksg_xd_id 
                                                      and ze.eksg = ? )

                 GROUP BY zlb.ART_NR,
                     zlb.VAR,
                     zlb.GEBI_NR,
                     zb.lager_lief_nr,
                     zb.hier_lfd,
            		 mbb.gebi,
      				 mld.uc4_verp_art,
      				 zpax.PROJEKT_XD_ID
                HAVING SUM( DECODE(
                    trunc(zlb.LIEFER_MENGE / 
                            zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))) *
                                zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))
                    , NULL
                    , trunc((zlb.BESTELL_MENGE-zlb.VERTEILTE_MENGE)/
                                zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate)))*
                                    zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))
                    ,trunc((zlb.LIEFER_MENGE- zlb.VERTEILTE_MENGE) / 
                            zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))) *
                                   zb020k01.get_miab_menge(zlb.art_nr,zlb.var,zlb.gebi_nr,zb.hier_lfd,lager_lief_nr,trunc(sysdate))))  >0
    """

  val GET_HISTORY_DATA_QUERY = """
    SELECT pa.sortierung sortGroup,
         store_self.art_nr articleNumber,
         store_self.var variantNumber,
         store_self.ek_gebi_nr gebiNo,
         store_self.subsys_art_nr subsysNumber,
         ma.art_bez articleDescription,
         mv.sorten_text sortText,
         mv.groessen_text sizeText,
         mbb.gebi CBB,
         store_self.miab_menge moq,
         zb020k01.get_order_factor(store_self.art_nr, store_self.var, store_self.ek_gebi_nr, ?, store_self.lager_lief_nr, trunc(store_self.bestell_dat)) orderFactor,
         mld.uc4_verp_art PT,
         store_self.lager_lief_nr DC,
         match_name dcName,
         store_self.sum_akt_menge orderedQuantity,
         store_self.liefer_dat deliveryDay,
  		 store_self.markt_bestell_nr_1 SON
    FROM   (  SELECT   lager_lief_nr,
                     bestell_dat,
                     liefer_dat,
                     art_nr,
                     var,
                     ek_gebi_nr,
                     projektartikel_xd_id,
                     subsys_art_nr,
                     SUM (akt_menge_1) sum_akt_menge,
                     markt_bestell_nr_1,
                     MAX (miab_menge) miab_menge
              FROM   (SELECT   DISTINCT s.bestell_typ,
                                        s.lager_lief_nr,
                                        s.hier_lfd,
                                        s.bestell_dat,
                                        s.liefer_dat,
                                        sa.tid,
                                        sa.art_nr,
                                        sa.var,
                                        sa.gebi_nr ek_gebi_nr,
                                        sa.projektartikel_xd_id,
                                        sa.subsys_art_nr,
                                        sa.akt_menge_1,
                                        sa.markt_bestell_nr_1,
                                        sa.miab_menge
                        FROM   zb_bestellung s, zb_bkz_verteilung sa
                       WHERE       s.tid = sa.tid
                               AND s.bestell_typ = 'SSSO'
                               AND s.hier_lfd = ?
                               AND s.bestell_dat = TRUNC (?)
                               AND NVL (sa.status_export_store, 'NEW') = 'EXP'
                               AND sa.akt_menge_1 > 0)
          GROUP BY   lager_lief_nr,
                     bestell_dat,
                     liefer_dat,
                     art_nr,
                     var,
                     ek_gebi_nr,
                     projektartikel_xd_id,
                     subsys_art_nr,
                     markt_bestell_nr_1) store_self,
         zb_projektartikel_xd pa,
         zb_projekte_xd p,
         zb_eksg_xd g,
         ma_ww_dat ma,
         ma_var_dat mv,
         ma_gebinde mbb,
         ma_gebi_log_dat mld,
         li_lieferant lf
   WHERE       1 = 1
         AND pa.art_nr = store_self.art_nr
         AND pa.var = store_self.var
         AND pa.gebi_nr = store_self.ek_gebi_nr
         AND pa.projektartikel_xd_id = store_self.projektartikel_xd_id
         AND TRUNC (?) BETWEEN pa.gueltig_ab AND pa.gueltig_bis 
         AND p.projekt_xd_id = pa.projekt_xd_id
         AND TRUNC (?) BETWEEN p.zeitr_von AND p.zeitr_bis  --pi_date
         AND g.eksg_xd_id = p.eksg_xd_id
         AND g.eksg = ?
         AND ma.art_nr = store_self.art_nr
         AND TRUNC (?) BETWEEN ma.gueltig_ab AND ma.gueltig_bis
         AND mv.art_nr = store_self.art_nr
         AND mv.var = store_self.var
         AND TRUNC (?) BETWEEN mv.gueltig_ab AND mv.gueltig_bis
         AND mbb.art_nr = store_self.art_nr
         AND mbb.gebi_nr = store_self.ek_gebi_nr
         AND mbb.kz_ek = 1
         AND mld.art_nr = mbb.art_nr
         AND mld.gebi_nr = mbb.gebi_nr
         AND TRUNC (?) BETWEEN mld.gueltig_ab AND mld.gueltig_bis
         AND lf.lief_nr = store_self.lager_lief_nr
    """
    val GET_REPORT_DATA_QUERY = """
    SELECT pa.sortierung sortGroup,
         store_self.art_nr articleNumber,
         store_self.var variantNumber,
         store_self.ek_gebi_nr gebiNo,
         store_self.subsys_art_nr subsysNumber,
         ma.art_bez articleDescription,
         mv.sorten_text sortText,
         mv.groessen_text sizeText,
         mbb.gebi CBB,
         store_self.miab_menge moq,
         zb020k01.get_order_factor(store_self.art_nr, store_self.var, store_self.ek_gebi_nr, ?, store_self.lager_lief_nr, trunc(store_self.bestell_dat)) orderFactor,
         mld.uc4_verp_art PT,
         store_self.lager_lief_nr DC,
         match_name dcName,
         store_self.sum_akt_menge orderedQuantity,
         store_self.liefer_dat deliveryDay,
  		 store_self.markt_bestell_nr_1 SON
    FROM   (  SELECT   lager_lief_nr,
                     bestell_dat,
                     liefer_dat,
                     art_nr,
                     var,
                     ek_gebi_nr,
                     projektartikel_xd_id,
                     subsys_art_nr,
                     SUM (akt_menge_1) sum_akt_menge,
                     markt_bestell_nr_1,
                     MAX (miab_menge) miab_menge
              FROM   (SELECT   DISTINCT s.bestell_typ,
                                        s.lager_lief_nr,
                                        s.hier_lfd,
                                        s.bestell_dat,
                                        s.liefer_dat,
                                        sa.tid,
                                        sa.art_nr,
                                        sa.var,
                                        sa.gebi_nr ek_gebi_nr,
                                        sa.projektartikel_xd_id,
                                        sa.subsys_art_nr,
                                        sa.akt_menge_1,
                                        sa.markt_bestell_nr_1,
                                        sa.miab_menge
                        FROM   zb_bestellung s, zb_bkz_verteilung sa
                       WHERE       s.tid = sa.tid
                               AND s.bestell_typ = 'SSSO'
                               AND s.hier_lfd = ?
                               AND s.bestell_dat = TRUNC (?)
                               AND sa.akt_menge_1 > 0)
          GROUP BY   lager_lief_nr,
                     bestell_dat,
                     liefer_dat,
                     art_nr,
                     var,
                     ek_gebi_nr,
                     projektartikel_xd_id,
                     subsys_art_nr,
                     markt_bestell_nr_1) store_self,
         zb_projektartikel_xd pa,
         zb_projekte_xd p,
         zb_eksg_xd g,
         ma_ww_dat ma,
         ma_var_dat mv,
         ma_gebinde mbb,
         ma_gebi_log_dat mld,
         li_lieferant lf
   WHERE       1 = 1
         AND pa.art_nr = store_self.art_nr
         AND pa.var = store_self.var
         AND pa.gebi_nr = store_self.ek_gebi_nr
         AND pa.projektartikel_xd_id = store_self.projektartikel_xd_id
         AND TRUNC (?) BETWEEN pa.gueltig_ab AND pa.gueltig_bis 
         AND p.projekt_xd_id = pa.projekt_xd_id
         AND TRUNC (?) BETWEEN p.zeitr_von AND p.zeitr_bis  --pi_date
         AND g.eksg_xd_id = p.eksg_xd_id
         AND g.eksg = ?
         AND ma.art_nr = store_self.art_nr
         AND TRUNC (?) BETWEEN ma.gueltig_ab AND ma.gueltig_bis
         AND mv.art_nr = store_self.art_nr
         AND mv.var = store_self.var
         AND TRUNC (?) BETWEEN mv.gueltig_ab AND mv.gueltig_bis
         AND mbb.art_nr = store_self.art_nr
         AND mbb.gebi_nr = store_self.ek_gebi_nr
         AND mbb.kz_ek = 1
         AND mld.art_nr = mbb.art_nr
         AND mld.gebi_nr = mbb.gebi_nr
         AND TRUNC (?) BETWEEN mld.gueltig_ab AND mld.gueltig_bis
         AND lf.lief_nr = store_self.lager_lief_nr
    """
  
  /**
   * Get Query for calculating lead time.
   * It is a def and not a val because if the server is not restarted overnight, the getDayColumn() function
   * will not be called again and the query will execute for the day before the current day
   */
  def getLeadTimeQuery = """
    	SELECT MIN(LIEFERZEIT1) leadTime,
		  MIN(NVL(""" + getDayColumn() + """, LIEFERZEIT1)) leadTimeException
		FROM ZB_BEST_SCHEMA_HIER_LIEF_WO_XD zbsh
		  JOIN zb_best_schema_xd zbsx
		    ON zbsh.best_schema_xd_id = zbsx.best_schema_xd_id
		  JOIN ZB_BEST_SCHEMA_GRP_XD zbsg
		    ON zbsx.best_schema_grp_xd_id = zbsg.best_schema_grp_xd_id
		  JOIN zb_eksg_xd zex on zbsg.eksg_xd_id = zex.eksg_xd_id
		WHERE TRUNC(SYSDATE) BETWEEN zbsx.gueltig_ab AND zbsx.gueltig_bis
		  AND zbsh.hier_lfd = ?
		  AND zex.eksg = ?
    """
    
  val QUERY_FOR_EXPORT= "{ ? = call ZB150K01.export_105_SSSO (?, ?, ?, ?, 1, ?, null, ?, 18) }"
  val QUERY_FOR_ORDERS = """
  						SELECT zlb.tid as tid,
  						  zlb.art_nr as art,
  						  zlb.var as var_nr,
  						  zlb.gebi_nr as gebi,
  						  zlb.BESTELL_MENGE as orderedQuantity,
  						  zlb.VERTEILTE_MENGE as distributedQuantity,
  						  zlb.LIEFER_MENGE as receivedQuantity,
  						  DECODE(zlb.LIEFER_MENGE, NULL, zlb.BESTELL_MENGE-zlb.VERTEILTE_MENGE,zlb.LIEFER_MENGE-zlb.VERTEILTE_MENGE) as availableQuantity
  						FROM zb_lief_bestellung zlb
  						JOIN zb_bestellung zb
  						ON zb.tid = zlb.tid
  						WHERE zb.bestell_typ ='STOC'
  						
  						AND zb.liefer_dat < sysdate --param delivery day
  						AND zlb.artikel_status = 'GRE'
  						AND DECODE(zlb.LIEFER_MENGE, NULL, zlb.BESTELL_MENGE-zlb.VERTEILTE_MENGE,zlb.LIEFER_MENGE-zlb.VERTEILTE_MENGE)>0
  						
    """
    
   val QUERY_FOR_UPDATING_STOCK_ORDERS = """
   				UPDATE zb_lief_bestellung
   				SET VERTEILTE_MENGE = ?
   				WHERE tid           = ?
   				AND art_nr          = ?
   				AND var             = ?
   				AND gebi_nr         = ?
     """
     
   val QUERY_FOR_ASSORTMENT_ID = """
   				SELECT PROJEKTARTIKEL_XD_id
   				FROM ZB_PROJEKTARTIKEL_XD
   				WHERE art_nr = ?
   				AND var      =?
   				AND gebi_nr  = ?
   				AND sysdate BETWEEN gueltig_ab AND gueltig_bis 
     """
    val QUERY_FOR_ART_INFO = """
                        select 
						  art.art_bez as artDesc 
						 ,art.gebi content_bundle 
						 ,art.sg_nummer  sgNr
						,ZB150K01.getSubsysNr(art.art_nr, art.var, art.gebi_nr, sysdate,?)  subsys
			            ,art.sorten_text sorttext
			            ,art.groessen_text sizetext
						from zb_artikel_view  art
						where  1=1
						and rownum  = 1 
						and art_nr  = ?
						and var     = ?
						and gebi_nr = ?
    					and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
          				and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
          				and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
	  				"""
     
  val QUERY_FOR_EKSG_ID = """
    select EKSG_XD_ID from zb_eksg_xd where eksg= ?
    """
  def buildOrdersAdditionalWhereClause(dcNo: String, articles: ListBuffer[SelfServiceStockOrderArticleEntity]) = {
    var clause: String = " "
    clause += "AND zb.lager_lief_nr = " + dcNo
    var isFirst = true
    if (!articles.isEmpty) {
      clause += " AND ("
      articles.foreach(entity => {
        if (isFirst) isFirst = false else clause += " OR "
        clause += "(zlb.art_nr = " + entity.art + " AND zlb.var = " + entity.variant + " AND zlb.gebi_nr = " + entity.gebi + ")"
      })
      clause += ")"
    }
    clause += " order by zlb.ART_NR, zlb.VAR, zlb.GEBI_NR, zb.liefer_dat asc for update"
    clause
  }
  
  def getQueryForOrders(dcNo: String, articles: ListBuffer[SelfServiceStockOrderArticleEntity])=QUERY_FOR_ORDERS+buildOrdersAdditionalWhereClause(dcNo,articles)

}
@Repository
class SelfServiceStockOrderDaoImpl {

  var jdbcTemplate: JdbcTemplate = _

  @Autowired
  def setDataSource(dataSource: DataSource) {
    this.jdbcTemplate = new JdbcTemplate(dataSource);
  }

  val mapping = (rs: ResultSet, i: Int) => {
    new SelfServiceStockOrderArticleEntity(
      0,
     "",
      rs.getInt("articleNumber"),
      rs.getInt("variantNumber"),
      rs.getInt("gebiNo"),
      rs.getFloat("moq"),
      0f,
      rs.getFloat("stock"),
      rs.getInt("DC"),
      "",
      rs.getInt("CBB"),
      rs.getString("PT"),
      rs.getLong("assortmentId"),
      0,
      "",
      "",
      "",
      rs.getInt("orderFactor") == 1)
  }
  
  val historyMapping = (rs: ResultSet, i: Int) => {
    new SelfServiceStockOrderArticleEntity(
      rs.getInt("sortGroup"),
      "",
      rs.getInt("articleNumber"),
      rs.getInt("variantNumber"),
      rs.getInt("gebiNo"),
      rs.getFloat("moq"),
      rs.getFloat("orderedQuantity"),
      0f,
      rs.getInt("DC"),
      rs.getString("dcName"),
      rs.getInt("CBB"),
      rs.getString("PT"),
      0l,
      rs.getInt("subsysNumber"),
      rs.getString("articleDescription"),
      rs.getString("sortText"),
      rs.getString("sizeText"),
      rs.getInt("orderFactor") == 1,
      rs.getDate("deliveryDay"),
      rs.getLong("SON"))
  }

  def getSelfServiceStockOrders(selfServiceStockOrderFilter: SelfServiceStockOrderFilter): List[SelfServiceStockOrderArticleEntity] = {
    if(selfServiceStockOrderFilter.storeHierLfd != None) {
      if (!selfServiceStockOrderFilter.isHistoryMode) {
        getArticles(selfServiceStockOrderFilter).toList
      } else {
        getHistoryData(selfServiceStockOrderFilter,true).toList
      }
    } else {
      List()
    }
  }
  def loadReportData(selfServiceStockOrderFilter: SelfServiceStockOrderFilter): List[SelfServiceStockOrderArticleEntity] = {
    if(selfServiceStockOrderFilter.storeHierLfd != None) {
      getHistoryData(selfServiceStockOrderFilter, false).toList
    } else {
      List()
    }
  }

  def export(articles: ListBuffer[SelfServiceStockOrderArticleEntity], filter: Option[SelfServiceStockOrderFilter], con: Connection): Int = {
    var result = 0
    con.setAutoCommit(false);
    var ordersStatement: PreparedStatement = null
    var eksgStatement: PreparedStatement = null
    var exportStatement: CallableStatement = null
    try {
      eksgStatement = con.prepareStatement(SelfServiceStockOrderDaoImpl.QUERY_FOR_EKSG_ID)
      eksgStatement.setInt(1, filter.get.getPurchaseAreaAsInt)
      var eksgResult = eksgStatement.executeQuery()
      var eksgId = 0l
      if (eksgResult.next()) {
        eksgId = eksgResult.getLong("EKSG_XD_ID")
      } else {
        result = -1
      }

      var articlesPerAssortment = articles.groupBy(_.assortmentId).values
      for (articlesListPerAssortment <- articlesPerAssortment) {
        var articlesPerDC = articlesListPerAssortment.groupBy(_.dcNumber).values
        for (articlesList <- articlesPerDC) {

          ordersStatement = con.prepareStatement(SelfServiceStockOrderDaoImpl.getQueryForOrders(articlesList.head.dcNumber.toString, articlesList))

          var orders = extractOrders(ordersStatement.executeQuery())
          // Check that the available quantities are still available
          var orderMap = orders.groupBy(_.avg)
          if (orders.size == 0) {
            result = 42
          articlesList.foreach(article => {
              article.availableQuantity = 0
            })

          } else {
            articlesList.foreach(article => {
              orderMap.get(article.avg) match {
                case Some(x) => {
            val availableQuantity = orderMap.get(article.avg).get.foldLeft(0f)((r, c) => r + Math.floor(c.getAvailableQuantity / article.moq).toInt * article.moq)
            if (availableQuantity < article.orderQuantity) {
              result = 42
              article.availableQuantity = availableQuantity
            }
                }
                case None => {
                  result = 42
                  article.availableQuantity = 0

                }

              }
          })
          }
          //Create the header of the order
          // Get the TID
          if (result == 0) {
            var tid_header: Long = getNextTID(con)

            var preparedStatementHead = con.prepareStatement(SelfServiceStockOrderDaoImpl.QUERY_FOR_DISTRIBUTION_HEADER_TAB)
            preparedStatementHead.setLong(1, tid_header) //TID
            preparedStatementHead.setDate(2, DateUtil.toSqlDate(filter.get.getDeliveryDay)) // distribution delivery Day
            preparedStatementHead.setInt(3, articlesList.head.dcNumber) //LAGER_LIEF_NR
            preparedStatementHead.setLong(4, eksgId) // HIER_LFD    (store id)
            preparedStatementHead.setLong(5, articlesList.head.assortmentId) // HIER_LFD    (store id)
            preparedStatementHead.setInt(6, getProjectVlXdId(articlesList.head.assortmentId, con)) //
            preparedStatementHead.setInt(7, filter.get.storeHierLfd.get) //
            preparedStatementHead.setInt(8, RootApp.vl_HierLfd) // hier_lfd_vl       
            /* To set the maintenance fields */
            preparedStatementHead.setString(9, filter.get.loggedInUserID.substring(0, 11))
            preparedStatementHead.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
            preparedStatementHead.setString(11, filter.get.loggedInUserID.substring(0, 11))
            preparedStatementHead.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))
            preparedStatementHead.execute()
            preparedStatementHead.close()
           
            var preparedStatementSteurung  = con.prepareStatement(SelfServiceStockOrderDaoImpl.QUERY_FOR_STEURUNG)
            preparedStatementSteurung.setLong(1, articlesList.head.assortmentId) //
            preparedStatementSteurung.setDate(2, DateUtil.toSqlDate(filter.get.getDeliveryDay)) // distribution delivery Day
            preparedStatementSteurung.setInt(3, RootApp.vl_HierLfd) // hier_lfd_vl       
            preparedStatementSteurung.setString(4, filter.get.loggedInUserID.substring(0, 11))
            preparedStatementSteurung.setString(5, filter.get.loggedInUserID.substring(0, 11))
            preparedStatementSteurung.setLong(6, filter.get.getPurchaseAreaAsInt) // EKSG
            preparedStatementSteurung.setInt(7, articlesList.head.dcNumber) //LAGER_LIEF_NR
            preparedStatementSteurung.execute()
            preparedStatementSteurung.close()
           
            //Create zb_bkz_verteilung entries
            for (article <- articlesList) {
              var orders = orderMap.get(article.avg).get
              var quantityToBeDistributed = article.orderQuantity
              for (order <- orders) {
                if (quantityToBeDistributed != 0) {
                  val quantityFromOrder = if (quantityToBeDistributed < order.getAvailableQuantity) quantityToBeDistributed else Math.floor(order.getAvailableQuantity / article.moq) * article.moq
                  if (quantityFromOrder != 0) {
                    createDistribution(article, quantityFromOrder.toFloat, tid_header, order, filter, con)
                    updateStockOrder(quantityFromOrder.toFloat, order, con)
                    quantityToBeDistributed -= quantityFromOrder.toFloat
                  }
                }
              }

            }
            exportStatement = con.prepareCall(SelfServiceStockOrderDaoImpl.QUERY_FOR_EXPORT)
            exportStatement.registerOutParameter(1, java.sql.Types.VARCHAR)
            exportStatement.setLong(2, articlesList.head.assortmentId)
            exportStatement.setDate(3, DateUtil.toSqlDate(new Date()))
            exportStatement.setDate(4, DateUtil.toSqlDate(filter.get.getDeliveryDay))
            exportStatement.setInt(5, RootApp.vl_HierLfd)
            exportStatement.setInt(6, filter.get.getPurchaseAreaAsInt)
            exportStatement.setInt(7, articlesList.head.dcNumber)
            exportStatement.execute()
            exportStatement.close()
          }
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("SelfServiceStockOrderDao() => doSave() SQL operation is failed:" ,sqlE)
        if (con != null) con.rollback()
        result = -1
        return result
      }
      case e: Throwable => {
        log.error("SelfServiceStockOrderDao() =>  doSave() operation is failed:" ,e)
        if (con != null) con.rollback()
        result = -1
        return result
      }
    } finally {
      if (result == 0) {
        con.commit()
        for (article <- articles) {
          article.availableQuantity -= article.orderQuantity
        }
      } else {
        con.rollback()
      }
      if (ordersStatement != null) ordersStatement.close()
      if (con != null) con.close()
    }

    result
  }
  
  def extractOrders(rs: ResultSet) = {
    var orders: ListBuffer[StockOrder] = new ListBuffer
    while (rs.next()){
      val order = new StockOrder(
    		  rs.getFloat("availableQuantity"), 
    		  rs.getFloat("orderedQuantity"), 
    		  rs.getFloat("distributedQuantity"), 
    		  rs.getFloat("receivedQuantity"), 
    		  rs.getInt("art"), 
    		  rs.getInt("var_nr"), 
    		  rs.getInt("gebi"), 
    		  rs.getInt("tid"))
      log.debug(order.toString)
      orders+=order
    }
    orders
  }

  def updateStockOrder(quantity: Float, order: StockOrder, con: Connection) = {
    printf(order.toString)
    var statement = con.prepareStatement(SelfServiceStockOrderDaoImpl.QUERY_FOR_UPDATING_STOCK_ORDERS)
    statement.setFloat(1, order.getDistributedQuantity + quantity) // GEBI_NR
    statement.setLong(2, order.getTid) // TID
    statement.setLong(3, order.getArtNr) // TID_LIEF
    statement.setInt(4, order.getVar) // ART_NR
    statement.setInt(5, order.getBundle) // VAR
    statement.executeUpdate()
    statement.close()
  }
 
   def createDistribution(article: SelfServiceStockOrderArticleEntity, quantity: Float, tid: Long,order: StockOrder, filter: Option[SelfServiceStockOrderFilter], con: Connection) = {
    var preparedStatementChild = con.prepareStatement(SelfServiceStockOrderDaoImpl.QUERY_FOR_DISTRIBUTION_CHILD_TAB)
    preparedStatementChild.setLong(1, tid) // TID
    preparedStatementChild.setLong(2, order.getTid) // TID_LIEF
    preparedStatementChild.setInt(3, article.art) // ART_NR
    preparedStatementChild.setInt(4, article.variant) // VAR
    preparedStatementChild.setInt(5, article.gebi) // GEBI_NR
    preparedStatementChild.setInt(6, article.subSysNo) // SUBSYS_ART_NR

    preparedStatementChild.setFloat(7, quantity) // AKT_MENGE_1
    preparedStatementChild.setFloat(8, quantity) // AKT_MENGE_1

    preparedStatementChild.setFloat(9, article.moq) // MIAB_MENGE
    preparedStatementChild.setInt(10, if (article.ordFactor) 1 else 0) // VIELFACH_KZ
          
     var expNr = getExpNr(getAssortmentId(article.avg,con),order.getTid, filter, con)
     preparedStatementChild.setInt(11, expNr)   //EXPORT_NUMMER
             
    preparedStatementChild.setString(12, filter.get.loggedInUserID.substring(0, 11)) //ERST_PERS_NR
    preparedStatementChild.setString(13, filter.get.loggedInUserID.substring(0, 11)) //AEND_PERS_NR
    preparedStatementChild.setObject(14, getAssortmentId(article.avg,con)) // PROJEKTARTIKEL_XD_ID
    
    preparedStatementChild.execute()
    preparedStatementChild.close()
  }  
   
   def getExpNr(projArtId: Long, tid: Long,filter: Option[SelfServiceStockOrderFilter], con: Connection): Int = {
    var result: Int = 0
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null

    try {
      log.debug(" qryToFetchExpNr=> " + SelfServiceStockOrderDaoImpl.qryToFetchExpNr)
      pstmt = con.prepareStatement(SelfServiceStockOrderDaoImpl.qryToFetchExpNr)
      pstmt.setInt(1, projArtId.toInt)
      pstmt.setLong(2, tid)
      pstmt.setDate(3, DateUtil.toSqlDate(filter.get.getDeliveryDay()))
      pstmt.setDate(4, DateUtil.getCurrentDate())

      /*in case after export, qty upd is performing then check  for the status of article group */
      
        
      pstmt.setString(5, STATUS_NEW); pstmt.setString(6, STATUS_NEW)
      
      rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("expNr")
      } //end of while  

      result match {
        case 0 => { // check for status STATUS_EPR
          pstmt.setString(5, STATUS_EPR)
          pstmt.setString(6, STATUS_EPR)

          rs = pstmt.executeQuery()
          while (rs.next()) {
            result = rs.getInt("expNr")
            if (result != 0) result = result + 1
          } //end of while
          result match {
            case 0 => { // check for status STATUS_EXP
              pstmt.setString(5, STATUS_EXP)
              pstmt.setString(6, STATUS_EXP)

              rs = pstmt.executeQuery()
              while (rs.next()) {
                result = rs.getInt("expNr")
                if (result != 0) result = result + 1
              } //end of while
            } // end of inner case 0

            case _ => {}

          } // end of inner match

        } // end of outer case 0

        case _ => {}

      } // end of outer match 

    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => getExpNr () Getting salesOrdNo failed :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  getExpNr ()  Getting salesOrdNo failed :" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()

    } //end of try
    if (result == 0) 2 else result
  } //end of getExpNr  
  
   def getAssortmentId(avg: ArtVarGeb, con: Connection): Long ={
     var result =0l
     var statement = con.prepareStatement(SelfServiceStockOrderDaoImpl.QUERY_FOR_ASSORTMENT_ID)
     statement.setInt(1, avg.artNo)
     statement.setInt(2, avg.varNo)
     statement.setInt(3, avg.gebNo)
     var rs = statement.executeQuery()
     if (rs.next) result = rs.getLong("PROJEKTARTIKEL_XD_id")
     if (statement!= null) statement.close()
     result
   }
 
  /**
   * Generate sequence ID  for the table zb_bestellung table from the sequence  TID_SEQ
   */
  def getNextTID(con: Connection): Long = {
    var seq: Long = -1;
    var preparedStatement: PreparedStatement = null
    try {
      preparedStatement = con.prepareStatement(SelfServiceStockOrderDaoImpl.QUERY_FOR_TID)
      log.debug(" query4TID =>" + SelfServiceStockOrderDaoImpl.QUERY_FOR_TID)
      if (con != null) {
        var rs = preparedStatement.executeQuery()
        if (rs.next()) seq = rs.getLong("tid")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error(" SelfServiceStockOrderDao() => getTID() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("SelfServiceStockOrderDao() => getTID() is failed:" ,e)
        throw e
      }
    } finally {
      if (preparedStatement != null) preparedStatement.close()
    } //end of try
    seq
  } //end of getTID
  
  def getLeadTime(selfServiceStockOrderFilter: SelfServiceStockOrderFilter): Int = {
    var result = 1
    val connection = RootApp.datasource.getConnection()
    var preparedStatement: PreparedStatement = null
    var leadTimeSt: Option[Int] = None
    var leadTimeExceptionSt: Option[Int] = None
     var leadTimeVL: Option[Int] = None
    var leadTimeExceptionVL: Option[Int] = None
    var list = List[Int]()

    try {
      preparedStatement = connection.prepareStatement(SelfServiceStockOrderDaoImpl.getLeadTimeQuery)
      preparedStatement.setInt(1, selfServiceStockOrderFilter.storeHierLfd.get)
      preparedStatement.setInt(2, selfServiceStockOrderFilter.getPurchaseAreaAsInt())
      
      var resultSet = preparedStatement.executeQuery() //search for exceptions on store level
      while (resultSet.next()) {
        leadTimeSt = Some(resultSet.getInt("leadTime"))
        if (resultSet.wasNull()) {
          leadTimeSt = None
        }else list =list.+:(leadTimeSt.get)
        
        leadTimeExceptionSt = Some(resultSet.getInt("leadTimeException"))
        if (resultSet.wasNull()) {
          leadTimeExceptionSt = None
        }else list =list.+:(leadTimeExceptionSt.get)
      }
      
//      if(leadTimeExceptionSt == None && leadTimeSt == None) { //no exceptions found. search on salesline level
        preparedStatement.setInt(1, RootApp.vl_HierLfd)
        resultSet = preparedStatement.executeQuery()

        while (resultSet.next()) {
          leadTimeVL = Some(resultSet.getInt("leadTime"))
          if (resultSet.wasNull()) {
            leadTimeVL = None
          }else list =list.+:(leadTimeVL.get)

          leadTimeExceptionVL = Some(resultSet.getInt("leadTimeException"))
          if (resultSet.wasNull()) {
            leadTimeExceptionVL = None
          }else list =list.+:(leadTimeExceptionVL.get)
        }
//      }
      
      list = list.sorted; result = list.head  
      
    } finally {
      if(connection != null) connection.close()
      if(preparedStatement != null) preparedStatement.close()
    }
    result
  }

  private def getHistoryData(selfServiceStockOrderFilter: SelfServiceStockOrderFilter, onlyExported:Boolean): ListBuffer[SelfServiceStockOrderArticleEntity] = {
    val query = if (onlyExported) {SelfServiceStockOrderDaoImpl.GET_HISTORY_DATA_QUERY}else{SelfServiceStockOrderDaoImpl.GET_REPORT_DATA_QUERY}

    var historyArticles = jdbcTemplate.queryAndMap(query, selfServiceStockOrderFilter.storeHierLfd.get,
        selfServiceStockOrderFilter.storeHierLfd.get, selfServiceStockOrderFilter.getOrderDay(), selfServiceStockOrderFilter.getOrderDay(),
        selfServiceStockOrderFilter.getOrderDay(), selfServiceStockOrderFilter.getPurchaseAreaAsInt(), selfServiceStockOrderFilter.getOrderDay(),
        selfServiceStockOrderFilter.getOrderDay(), selfServiceStockOrderFilter.getOrderDay())(historyMapping).to[ListBuffer]

    historyArticles
  }
  
  private def getArticles(selfServiceStockOrderFilter: SelfServiceStockOrderFilter): ListBuffer[SelfServiceStockOrderArticleEntity] = {
    var articleMD: HashMap[ArtVarGeb, ArticleInfoEntity] = null;
    var con:Connection=null
    
     var hmFilterdArtMD      = new HashMap[ArtVarGeb, ArticleInfoEntity]
 
    /* Get the In Memory Article Information */
    try {
      articleMD = RootApp.proxyMD.getArticleInfoMap()
    } catch {
      case e: Exception => {
        throw new Exception("  In memory data not loaded.Please contact Administrator...")
      }
    }

    val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(selfServiceStockOrderFilter.orderDay.get)

    val filterCriteria = (ele: ArtDCStoreTreeEntity) => {
      (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2 &&
        (selfServiceStockOrderFilter.orderDay.get.compareTo(ele.fromDt) >= 0 && selfServiceStockOrderFilter.orderDay.get.compareTo(ele.toDt) <= 0))
    }
    val mdResult = artDcStInfoMap.filter(ele => filterCriteria(ele))
    val tempList = ListBuffer[SelfServiceStockOrderArticleEntity]()

    var articlesWithQuantities = jdbcTemplate.queryAndMap(SelfServiceStockOrderDaoImpl.GET_ARTICLES_WITH_STOCK_QUERY, selfServiceStockOrderFilter.getPurchaseAreaAsInt)(mapping).to[ListBuffer]
    articlesWithQuantities.foreach(ele => {
      if (mdResult.filter(artMD => { ele.avg == artMD.avg && ele.dcNumber == artMD.dcId && selfServiceStockOrderFilter.storeHierLfd.get == artMD.hierLfd }).size > 0) tempList.+=(ele)
    })
    articlesWithQuantities = tempList
    if (!articlesWithQuantities.isEmpty) {
      var articleInfoEntity: ArticleInfoEntity = null;
      var prst :PreparedStatement = null; 
      
      articlesWithQuantities.foreach((selfServiceStockOrderArticleEntity: SelfServiceStockOrderArticleEntity) => {
        if (articleMD.get(selfServiceStockOrderArticleEntity.avg) != None &&
          articleMD.get(selfServiceStockOrderArticleEntity.avg).get.eksg == selfServiceStockOrderFilter.getPurchaseAreaAsInt()) {
          articleInfoEntity = articleMD.get(selfServiceStockOrderArticleEntity.avg).get
	      selfServiceStockOrderArticleEntity.articleDescription_=(articleInfoEntity.articleDescription)
	      selfServiceStockOrderArticleEntity.subSysNo_=(articleInfoEntity.subSysNr)
	      selfServiceStockOrderArticleEntity.sortGroupNumber_=(articleInfoEntity.sgNr)
	      selfServiceStockOrderArticleEntity.sortText_=(articleInfoEntity.sortText)
	      selfServiceStockOrderArticleEntity.sizeText_=(articleInfoEntity.sizeText)
       	  selfServiceStockOrderArticleEntity.merchGrp_=(articleInfoEntity.merchandiseGroup)
        } else {
          try {
             con = RootApp.datasource.getConnection
            prst = con.prepareStatement(SelfServiceStockOrderDaoImpl.QUERY_FOR_ART_INFO)

            prst.setInt(1, RootApp.vl_HierLfd)
            prst.setInt(2, selfServiceStockOrderArticleEntity.art)
            prst.setInt(3, selfServiceStockOrderArticleEntity.variant)
            prst.setInt(4, selfServiceStockOrderArticleEntity.gebi)
            prst.setDate(5, DateUtil.toSqlDate(new Date()))
            prst.setDate(6, DateUtil.toSqlDate(new Date()))
            prst.setDate(7, DateUtil.toSqlDate(new Date()))

            val rs = prst.executeQuery()
            while (rs.next()) {
              val artDesc = rs.getString("artDesc")
              val content_bundle = rs.getInt("content_bundle")
              val sgNr = rs.getInt("sgNr")
              val subsys = rs.getInt("subsys")
              val sorttext = rs.getString("sorttext")
              val sizetext = rs.getString("sizetext")
              selfServiceStockOrderArticleEntity.articleDescription_=(artDesc)
              selfServiceStockOrderArticleEntity.subSysNo_=(subsys)
              selfServiceStockOrderArticleEntity.sortGroupNumber_=(sgNr)
              selfServiceStockOrderArticleEntity.sortText_=(sorttext)
              selfServiceStockOrderArticleEntity.sizeText_=(sizetext)
           } // end of while loop
            if (rs != null) rs.close()
          } catch {
            case sqlE: SQLException => {
              log.error("setArticleInfo  failed:" ,sqlE)
              throw sqlE
            }
            case e:Throwable => {
              log.error("setArticleInfo  failed:" ,e)
              throw e
            }
           
          } //end of try
           finally {   
      if (prst != null) prst.close()
       if (con != null) con.close()
    }
	      
        }
	      if(SelfServiceStockOrderDaoImpl.dcList.isDefinedAt(selfServiceStockOrderArticleEntity.dcNumber))selfServiceStockOrderArticleEntity.dcName_=(SelfServiceStockOrderDaoImpl.dcList.get(selfServiceStockOrderArticleEntity.dcNumber).get.dcName)
	    })
    }
    
    /**filter the articles based on merchandise group */
     if(selfServiceStockOrderFilter.merchGrp != null && !selfServiceStockOrderFilter.merchGrp.equals("")){
         articlesWithQuantities = getArtBsdOnMerchandiseGroupSearch(selfServiceStockOrderFilter.merchGrp, articlesWithQuantities) // pass hmResult as parameter
      }    
  
     articlesWithQuantities
    
  }

  def getArtBsdOnMerchandiseGroupSearch(merGroupId: String, artMD: ListBuffer[SelfServiceStockOrderArticleEntity]): ListBuffer[SelfServiceStockOrderArticleEntity] = {
    var hmResult = ListBuffer[SelfServiceStockOrderArticleEntity]()
    if (merGroupId != null && merGroupId.trim() != "") {

      if (merGroupId.trim().endsWith("/")) {
        artMD.foreach(ele => if (ele.merchGrp.trim().toLowerCase.startsWith(merGroupId.trim().toLowerCase)) {
          hmResult += (ele) // add to the map
        })

      } else {
        //   var criteria = merGroupId
        artMD.foreach(ele => if (ele.merchGrp.trim.equalsIgnoreCase(merGroupId.trim().toLowerCase)) {
          hmResult += (ele) // add to the map
        })
      }
      // end of else 
    } // end of "artDesc" null check

    hmResult
  }//end of getArtBsdOnArtDescSearch   

 class StockOrder(
    availableQuantity: Float,
    orderedQuantity: Float,
    distributedQuantity: Float,
    receivedQuantity: Float,
    art: Int,
    var_nr: Int,
    gebi: Int,
    tid: Int) {
    def avg = new ArtVarGeb(art, var_nr, gebi)  
    def getAvailableQuantity=availableQuantity
    def getTid = tid
    def getArtNr = art
    def getVar = var_nr
    def getBundle = gebi
    def getDistributedQuantity = distributedQuantity
    override def toString() = {
      "availableQuantity: " + availableQuantity + ", " +
        "orderedQuantity: " + orderedQuantity + ", " +
        "distributedQuantity: " + distributedQuantity + ", " +
        "receivedQuantity: " + receivedQuantity + ", " +
        "art: " + art + ", " +
        "var_nr: " + var_nr + ", " +
        "gebi: " + gebi + ", " +
        "tid: " + tid
    }
  }
 
  /* To get the sales line id by giving project ID */
  def getProjectVlXdId(projXdId: Long, con: Connection): Int = {
    var result: Int = -1
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(SelfServiceStockOrderDaoImpl.sqlToFetchProjVlXdId)
      pstmt.setLong(1, projXdId)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("PROJEKT_VL_XD_ID")
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error(" OMXDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getProjectVlXdId  
}