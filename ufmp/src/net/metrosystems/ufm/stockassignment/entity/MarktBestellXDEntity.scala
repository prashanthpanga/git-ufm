package net.metrosystems.ufm.stockassignment.entity

import java.lang.{Boolean => JBoolean}
import java.util.Date

@serializable    
case class MarktBestellXDEntity (
		var markt_best_dat_status_xd_id: Int,
        var markt_bestell_xd_id: Int,
        var hier_lfd: Int, 
        var lager_lief_nr: Int
		)
		
@serializable    
case class MarktBestellVorbestEntity (
		var vorbest_nr: Int,
        var markt_bestell_art_id: Int,
        var vorbest_art_id: Int,
        var lager_lief_nr: Int,
        var hier_lfd: Int
		)
		

