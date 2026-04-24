package net.metrosystems.ufm.supplierassignment.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.Connection
import java.sql.ResultSet
import java.sql.SQLException
import java.sql.Types
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import java.sql.CallableStatement
import net.metrosystems.base.util.DateUtil
import java.util.Date
import java.util.Calendar

@serializable
class SuppAssStoreGlue() extends DBGlue[SuppAssStoreEntity]{

	def defaultMapping = (rs: ResultSet) => new SuppAssStoreEntity(  rs.getInt("dc_no")
		  													  , rs.getInt("sid")
                                                              , rs.getBoolean("fixed")
                                                              , rs.getString("store_name")
                                                              , rs.getFloat("wish_qty_1")
                                                              , rs.getFloat("wish_qty_2")
                                                              , rs.getFloat("wish_qty_3")
                                                              , rs.getFloat("wish_qty_4")
                                                              , rs.getFloat("ass_qty_1")
                                                              , rs.getFloat("ass_qty_2")
                                                              , rs.getFloat("ass_qty_3")
                                                              , rs.getFloat("ass_qty_4")
                                                              , rs.getFloat("qty_gap")
                                                              , rs.getInt("hier_lfd")
                                                              , rs.getInt("tid")
                                                              , rs.getInt("tid_lief")
                                                              , rs.getInt("st_ord_art_id")
                                                              )
  
	def load(id: Int) = loadAll.head
    def loadAll() = _load("",Nil)

    /**
     * this method can be called if one wants to persist a single store in an own transaction
     * It will create a connection and then call the  
     * save(entity : SuppAssStoreEntity, con : Connection)
     * function
     */
    def save(entity : SuppAssStoreEntity) = {
	// TODO create connection and call the overloaded save method and transfer the connection into it
	}
    def save(entity : SuppAssStoreEntity, con : Connection) = {
	  // check which type of change needs to be persisted
	  if (entity.getChangeType == StateChangeType.UPDATE) {
	    doPersistUpdateNew(entity, con)
	  }
	  // TODO do persist for ADD
	  // TODO do persist for DELETE
    } 

	/*def doPersistUpdateOld(entity : SuppAssStoreEntity, con : Connection) = {
      val pstmnt = con.prepareStatement(updateQtyStatementOld)
      try {
	      pstmnt.setFloat(1, entity.wishQty1)
	      pstmnt.setFloat(2, entity.wishQty2)
	      pstmnt.setFloat(3, entity.wishQty3)
	      pstmnt.setFloat(4, entity.wishQty4)
	      pstmnt.setInt(5, entity.marktBestellArtXdId)
	        
	      pstmnt.executeUpdate()
      } finally {
    	  if (pstmnt != null) pstmnt.close()  
      }

      
	}*/
	
	 /**In Redesign of Supplier Assignment screen Update is done in new data model */
  def doPersistUpdateNew(entity: SuppAssStoreEntity, con: Connection) = {
    val pstmnt = con.prepareStatement(updateQtyStatementNew)
    try {
      pstmnt.setFloat(1, entity.wishQty1)
      pstmnt.setFloat(2, entity.wishQty2)
      pstmnt.setFloat(3, entity.wishQty3)
      pstmnt.setFloat(4, entity.wishQty4)
      pstmnt.setInt(5, entity.tid)
      pstmnt.setInt(6, entity.avg.artNo)
      pstmnt.setInt(7, entity.avg.varNo)
      pstmnt.setInt(8, entity.avg.gebNo)

      pstmnt.executeUpdate()
    } finally {
      if (pstmnt != null) pstmnt.close()
	}

  }
    
    
    def loadStoreInfoForArticle(suppAssSelectedEntity : SuppAssSelectedEntity) = {
      val storeInfoList = _load("""select lager_lief_nr dc_no
 , c.bkz sid
 , b.verteil_kz fixed
 , c.bname store_name
 , b.soll_menge_1 wish_qty_1
 , b.soll_menge_2 wish_qty_2
 , b.soll_menge_3 wish_qty_3
 , b.soll_menge_4 wish_qty_4
 , b.akt_menge_1 ass_qty_1
 , b.akt_menge_2 ass_qty_2
 , b.akt_menge_3 ass_qty_3
 , b.akt_menge_4 ass_qty_4
 , (b.soll_menge_1 +  b.soll_menge_2 + b.soll_menge_3 + b.soll_menge_4) - (b.akt_menge_1 + b.akt_menge_2 + b.akt_menge_3 + b.akt_menge_4) qty_gap
 , a.hier_lfd hier_lfd
 , b.tid tid
 , b.tid_lief tid_lief
 , null st_ord_art_id
 from zb_bestellung a, zb_bkz_verteilung b , zb_rt_bkz2_view c
 where a.tid = b.tid
 and a.bestell_dat = trunc(sysdate) 
 and b.art_nr = ?
 and b.var = ? 
 and b.gebi_nr = ?
 and a.erste_zweite_lief_kz = ?
 and a.liefer_dat = ?
 and (b.soll_menge_1 != 0 OR b.soll_menge_2 != 0 OR b.soll_menge_3 != 0 OR b.soll_menge_4 != 0) 
 and a.hier_lfd = c.hier_lfd and trunc(sysdate) between c.gueltig_ab and c.gueltig_bis
 """, List(suppAssSelectedEntity.artNo
     		, suppAssSelectedEntity.varNo
     		, suppAssSelectedEntity.bundleNo
     		, suppAssSelectedEntity.cutOffTime
     		, suppAssSelectedEntity.deliveryDaySID))
     		
 	suppAssSelectedEntity.storeList = storeInfoList
	}

  
  /**In Redesign of Supplier Assignment screen Update is done in new data model */
  val updateQtyStatementNew = """update zb_bkz_verteilung set soll_menge_1 = ?
	 , soll_menge_2 = ?
	 , soll_menge_3 = ?
	 , soll_menge_4 = ?
	 where tid = ?
	 and art_nr = ?
	 and var = ?
	 and gebi_nr = ? """
    
}