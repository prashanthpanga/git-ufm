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
class SuppAssArticleGlue extends DBGlue[SuppAssArticleEntity]{
	def defaultMapping = (rs: ResultSet) => new SuppAssArticleEntity( 0 //var projArtId: Int
														            , 0 //var _sortgroup: Int
																	, 0 //var _artNo: Int
																	, 0 //var _varNo: Int
																	, null //var _varDesc : String
																	, 0 //var _bundleNo : Int
																	, 0 //var _subSysNo: Int
																	, null //var _articleDesc : String
																	, null //var _sortText: String
																	, null //var _sizeText: String
																	, 0 //var _cbb : Int			
																	, 0f //var _wishQty : Float 
																	, 0f //var _assQty  : Float
																	, 0f //var _qtyGap  : Float
																	, 0f //var _remQty  : Float
																	, 0f //var _pushQty : Float
																	, 0 //var tid: Int = -1
																	, null //var dcEntities: ListBuffer[SuppAssDCEntity] = new ListBuffer()	
                                                              )
  
	def load(id: Int) = loadAll.head
    def loadAll() = _load("",Nil)
    def save(entity : SuppAssArticleEntity) = {
      //TODO save the changed article wishes
	  
    } 
}