package net.metrosystems.ufm.storequantities.entity

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.persistence.Persistable
//import net.metrosystems.ufm.storequantities.entity.StoreQtyArticleEntity
import java.util.Date



@serializable
case  class SplitEntity2 (     var qty1:    Float
    						  ,var qty2:    Float
    						  ,var qty3:    Float
    						  ,var qty4:    Float
    						  ,var  pos1:   Int =0
    						  ,var  pos2:   Int =0
    						  ,var  pos3:   Int =0
    						  ,var  pos4:   Int =0   						  
							) extends Persistable[StoreQtyArticleEntity] with StateChange{
  
  val tablename = ""
}