package net.metrosystems.ufm.totalOrderAmount.glue

import java.sql.ResultSet

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log

class TotalOrderAmountSuppDateGlue extends DBGlue[java.util.Date] {

  def defaultMapping = (rs: ResultSet) =>( rs.getDate("suppDate") )

  def loadAll() = {
    var resUsingNightrun:List[java.util.Date] = 
      try {
        //If the nut run is not run properly we get the result as null so NVL is added
        _load("""
            SELECT     
            NVL((min(a.liefertag_1) + ZB010K01.get_n_value('CORRECTION_LEADTIME_BBXD', 'ALL', 'ZB')), sysdate + 1) suppDate
            FROM 
            zb_t_liefertage a
            WHERE 
            a.order_date = trunc(sysdate)
            """, Nil)
      }catch{
        case e: Throwable => log.error("problem on loading SupportDate for TOA:" ,e);
        List[java.util.Date]();
      }
    
    var allDeliveryDays: List[java.util.Date] = if (resUsingNightrun.isEmpty) {
      _load(""" SELECT  trunc(sysdate+1) as suppDate from DUAL """, Nil)
    } else {
      resUsingNightrun
    }
    log.debug("Delivery date for TOA: " + resUsingNightrun)
    allDeliveryDays
  }

  def load(id: Int) = _load("""
    SELECT 
    (min
    (a.liefertag_1) + ZB010K01.get_n_value('CORRECTION_LEADTIME_BBXD', 'ALL', 'ZB')) suppDate
    FROM 
    zb_t_liefertage a
    WHERE 
    a.order_date = trunc(sysdate)
    """, List(id)).head

  def save() = {}
  def save(entitiy: java.util.Date) = {}
  def update(entity: java.util.Date) = {}
}