package net.metrosystems.ufm.stockmovement.entity

import java.util.Comparator
import net.metrosystems.ufm.suppliercommunication.entity.OrderArticleEntity
import scala.collection.JavaConversions._

object SMArtComparator extends Ordering[StockMovementArticleEntity] {

  /** Compare OrderArticleEntity Objects hierarchy of OrderNumber,EmptyArtcle,ArticleNumber,VariantNumber,BundleNumber*/

  override def compare(oa1: StockMovementArticleEntity, oa2: StockMovementArticleEntity): Int = {
    if (oa1 == null && oa2 == null) 0
    else if (oa1 != null && oa2 == null) 1
    else if (oa1 == null && oa2 != null) -1
    else {

      var retVal =  oa1.artNr.compareTo(oa2.artNr)
      if (retVal == 0) {
        retVal =  oa1.varNr.compareTo(oa2.varNr)
        if (retVal == 0) {
          retVal = oa1.gebiNr.compareTo(oa2.gebiNr)
          if (retVal == 0) {
            retVal = oa1.ordNo.compareTo(oa2.ordNo)
            if (retVal == 0) {
              retVal = if (oa1.id == oa2.id) 0
              else if (oa1.id < oa2.id) 1
              else   - 1

            }
          }
        }

      }
      retVal
    }
  }
}

object SMStoreComparator extends Ordering[StockMovementArticleEntity] {

  /** Compare OrderArticleEntity Objects hierarchy of OrderNumber,EmptyArtcle,ArticleNumber,VariantNumber,BundleNumber*/

  override def compare(oa1: StockMovementArticleEntity, oa2: StockMovementArticleEntity): Int = {
    if (oa1 == null && oa2 == null) 0
    else if (oa1 != null && oa2 == null) 1
    else if (oa1 == null && oa2 != null) -1
    else {

      var retVal =  oa1.artNr.compareTo(oa2.artNr)
      if (retVal == 0) {
        retVal =  oa1.varNr.compareTo(oa2.varNr)
        if (retVal == 0) {
          retVal = oa1.gebiNr.compareTo(oa2.gebiNr)
          if (retVal == 0) {
            retVal = oa1.ordNo.compareTo(oa2.ordNo)
            if (retVal == 0) {
              retVal =  oa1.sid.compareTo(oa2.sid)
              if (retVal == 0) {
              retVal = if (oa1.id == oa2.id) 0
              else if (oa1.id < oa2.id) 1
              else   - 1

            }

            }
          }
        }

      }
      retVal
    }
  }
}