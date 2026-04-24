package net.metrosystems.ufm.storequantities.entity

import scala.annotation.serializable

import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.StateChange



@serializable
case  class SplitEntity1 (
    						   var qty1:    Float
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