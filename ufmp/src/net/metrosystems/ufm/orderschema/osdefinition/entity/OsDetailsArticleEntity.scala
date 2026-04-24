package net.metrosystems.ufm.orderschema.osdefinition.entity

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.StateChangeType
import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable
case class OsDetailsArticleEntity (var art_no: Int
									, var art_bez: String
									, var sorten_text: String
									, var varnr: Int
									, var gebi_nr: Int
									, var validFrom: Date
									, var validTill:Date
									, var selected: Boolean = false
									, var best_schema_xd_id: Int = 0
									, var best_schema_artikel_xd_id: Int = 0
									, var best_schema_art_vl_xd_id: Int = 0
									, var best_schema_grp_vl_xd_id: Int = 0
									, var sgNr : String = ""
									, var subSys : Int = 0
									, var sizeText : String = ""
//									, var promotion : String = ""
									, var cbb : Int = 0) 
    								extends Persistable[OsDetailsArticleEntity] with StateChange{
  
	val tablename = ""

	/** To set the required change type */
	override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state }//end of setChangeType
  
    def toCSV(indent:Int):String = {
     var s = ""
     for(i <- 0 until indent) s+= ";"
     s+=art_no + ";" + varnr + ";" + gebi_nr + ";" + art_bez + ";" + sorten_text
     s;
   }
    
    def avg = new ArtVarGeb(art_no, varnr, gebi_nr)
}