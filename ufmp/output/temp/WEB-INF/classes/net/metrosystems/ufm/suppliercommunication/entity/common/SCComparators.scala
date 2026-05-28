package net.metrosystems.ufm.suppliercommunication.entity.common

import java.util.Comparator
import net.metrosystems.ufm.suppliercommunication.entity.OrderArticleEntity
import scala.collection.JavaConversions._

object SCComparators extends Ordering[OrderArticleEntity] {
  
 /** Compare OrderArticleEntity Objects hierarchy of OrderNumber,EmptyArtcle,ArticleNumber,VariantNumber,BundleNumber*/
  
  override def compare(oa1: OrderArticleEntity, oa2: OrderArticleEntity): Int = {
    if (oa1 == null && oa2 == null) 0
    else if (oa1 != null && oa2 == null) 1
    else if (oa1 == null && oa2 != null) -1
    else {
      var retVal = if (oa1.getOrderNumber() == null && oa2.getOrderNumber() == null) 0
      else if (oa1.getOrderNumber() != null && oa2.getOrderNumber() == null) 1
      else if (oa1.getOrderNumber() == null && oa2.getOrderNumber() != null) -1
      else oa1.getOrderNumber().compareTo(oa2.getOrderNumber())
      if (retVal == 0) {
        retVal = if (oa1.getEmptyArticle() && oa2.getEmptyArticle() || !oa1.getEmptyArticle() && !oa2.getEmptyArticle()) 0
        else { if (oa1.getEmptyArticle() && !oa2.getEmptyArticle()) 1 else -1 }
        if (retVal == 0) {
          retVal = if (oa1.getArticleNumber() == 0 && oa2.getArticleNumber() == 0) 0
          else if (oa1.getArticleNumber() != 0 && oa2.getArticleNumber() == 0) 1
          else if (oa1.getArticleNumber() == 0 && oa2.getArticleNumber() != 0) -1
          else oa1.getArticleNumber().compareTo(oa2.getArticleNumber())
          if (retVal == 0) {
            retVal = if (oa1.getVariantNumber() == 0 && oa2.getVariantNumber() == 0) 0
            else if (oa1.getVariantNumber() != 0 && oa2.getVariantNumber() == 0) 1
            else if (oa1.getVariantNumber() == 0 && oa2.getVariantNumber() != 0) -1
            else oa1.getVariantNumber().compareTo(oa2.getVariantNumber())
            if (retVal == 0) {
              retVal = if (oa1.getBundleNumber() == 0 && oa2.getBundleNumber() == 0) 0
              else if (oa1.getBundleNumber() != 0 && oa2.getBundleNumber() == 0) 1
              else if (oa1.getBundleNumber() == 0 && oa2.getBundleNumber() != 0) -1
              else oa1.getBundleNumber().compareTo(oa2.getBundleNumber())
            }
          }
        }
      }
      retVal
    }
  }
}