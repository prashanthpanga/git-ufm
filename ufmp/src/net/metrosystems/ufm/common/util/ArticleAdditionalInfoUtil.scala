package net.metrosystems.ufm.common.util

import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDArticleEntity
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.storequantities.entity.StoreQtyArticleEntity
import java.util.Date
import net.metrosystems.ufm.stockordercorr.entity.StkOrdCorrArticleEntity
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.RootAppConstants
import java.sql.Connection
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.dsd.entity.DSDOrdEntity
import net.metrosystems.ufm.projectarticle.entity.ProjectArtEntity
import net.metrosystems.ufm.project.entity.ProjectEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import java.sql.PreparedStatement
import java.sql.SQLException
import net.metrosystems.base.util.DateUtil

object ArticleAdditionalInfoUtil {
  
  def setSelfServiceStockOrderInfo[SelfServiceStockOrder](orderList:ListBuffer[SelfServiceStockOrderArticleEntity],con:Connection):ListBuffer[SelfServiceStockOrderArticleEntity]={
    
               
//              val orderListGroup = orderList.groupBy(_.stockOrderDay)
//              orderListGroup.foreach(groupElement => {
//                //val mdArts = RootApp.proxyMD.getArticleInfoMap(grpEle._1).values
//                groupElement._2.foreach(selfServiceStockOrderEntity => {
//                  val mdArts = RootApp.proxyMD.getArticleInfoMap(groupElement._1, selfServiceStockOrderEntity.avg, con).values
//                  mdArts.filter(_.avg == selfServiceStockOrderEntity.avg).nonEmpty match {
//                    case true => {
//                      val mdArt = mdArts.filter(_.avg == selfServiceStockOrderEntity.avg).head
//                      selfServiceStockOrderEntity.articleDescription_=(mdArt.articleDescription)
//                      selfServiceStockOrderEntity.sortText_=(mdArt.sortText)
//                      selfServiceStockOrderEntity.sizeText_=(mdArt.sizeText)
//                    }
//                    case false => /* Do nothing */
//                  }
//                })
//              })
//              orderList
    ListBuffer()
    
  }

  /**
   * To set the article additional info like art desc, sort text and size text
   */
  def setOMArtAddlInfo[T](artLi: ListBuffer[T], con: Connection): ListBuffer[T] = {
    /* 1EGT151323 - ES MCC UFM Online article description */
    (RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES)) match {
      case true => {
        artLi.nonEmpty match {
          case true => {

            if (artLi.head.isInstanceOf[OMSOOrderEntity]) {
              val omSOLi = artLi.asInstanceOf[ListBuffer[OMSOOrderEntity]]
              val omSOMap = omSOLi.groupBy(_.ordDay)
              omSOMap.foreach(mapEle => {
                //val mdArts = RootApp.proxyMD.getArticleInfoMap(mapEle._1).values
                mapEle._2.foreach(ord => {
                  ord.articles.foreach(resArt => {
                    val mdArts = RootApp.proxyMD.getArticleInfoMap(mapEle._1, resArt.avg, con).values
                    mdArts.filter(_.avg == resArt.avg).nonEmpty match {
                      case true => {
                        resArt.desc_=(mdArts.filter(_.avg == resArt.avg).head.articleDescription)
                      }
                      case false => /* Do nothing */
                    }
                  })
                })
              })

            } else if (artLi.head.isInstanceOf[OMSDArticleEntity]) {

              val omSDLi = artLi.asInstanceOf[ListBuffer[OMSDArticleEntity]]
              val omSDLiGroup = omSDLi.groupBy(_.stocOrdDay)
              omSDLiGroup.foreach(grpEle => {
                //val mdArts = RootApp.proxyMD.getArticleInfoMap(grpEle._1).values
                grpEle._2.foreach(resArt => {
                  val mdArts = RootApp.proxyMD.getArticleInfoMap(grpEle._1, resArt.avg, con).values
                  mdArts.filter(_.avg == resArt.avg).nonEmpty match {
                    case true => {
                      val mdArt = mdArts.filter(_.avg == resArt.avg).head
                      resArt.artDesc_=(mdArt.articleDescription)
                      resArt.sortText_=(mdArt.sortText)
                      resArt.sizeText_=(mdArt.sizeText)
                    }
                    case false => /* Do nothing */
                  }
                })
              })

            } else if (artLi.head.isInstanceOf[OMXDArticleEntity]) {

              val omXDLi = artLi.asInstanceOf[ListBuffer[OMXDArticleEntity]]
              val omXDLiGroup = omXDLi.groupBy(_.stocOrdDay)
              omXDLiGroup.foreach(grpEle => {
                //val mdArts = RootApp.proxyMD.getArticleInfoMap(grpEle._1).values
                grpEle._2.foreach(resArt => {
                  val mdArts = RootApp.proxyMD.getArticleInfoMap(grpEle._1, resArt.avg, con).values
                  mdArts.filter(_.avg == resArt.avg).nonEmpty match {
                    case true => {
                      val mdArt = mdArts.filter(_.avg == resArt.avg).head
                      resArt.artDesc_=(mdArt.articleDescription)
                      resArt.sortText_=(mdArt.sortText)
                      resArt.sizeText_=(mdArt.sizeText)
                    }
                    case false => /* Do nothing */
                  }
                })
              })

            } else if (artLi.head.isInstanceOf[SAArticleEntity]) {
              val saArtLi = artLi.asInstanceOf[ListBuffer[SAArticleEntity]]
              saArtLi.foreach(ele => {
                val mdArts = RootApp.proxyMD.getArticleInfoMap(ele.ordDay, ele.avg, con).values
                mdArts.nonEmpty match {
                  case true => {
                    val mdArt = mdArts.head
                    ele.desc_=(mdArt.articleDescription)
                    ele.varDesc_=(mdArt.sortText)
                    // ele.sizeText_=(mdArt.sizeText)
            }
                  case false => /* Do nothing */
                }
              })
            }
          } //end of setting online article description.

          case _ => /* No articles exists, empty check Do nothing */
        }
      }

      case _ => /* Parameter is N, No need to set online art description, do nothing */
    } //end of parameter check

    artLi
  } //end of setArtAdditonalInfo 

  /**
   * To set the article additional info like art desc, sort text and size text for store quantities article list
   */

  def setSQArtAddlInfo[K, V](artMap: HashMap[K, V], ordDay: Date, con: Connection): HashMap[K, V] = {
    /* 1EGT151323 - ES MCC UFM Online article description */
    (RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES)) match {
      case true => {
        artMap.nonEmpty match {
          case true => {
            if (artMap.values.head.isInstanceOf[StoreQtyArticleEntity]) {
              val sqLi = artMap.asInstanceOf[HashMap[ArtVarGeb, StoreQtyArticleEntity]]
              //val mdArts = RootApp.proxyMD.getArticleInfoMap(ordDay).values
              sqLi.foreach(artEle => {
                val mdArts = RootApp.proxyMD.getArticleInfoMap(ordDay, artEle._2.avg, con).values
                mdArts.filter(_.avg == artEle._2.avg).nonEmpty match {
                  case true => {
                    val mdArt = mdArts.filter(_.avg == artEle._2.avg).head
                    artEle._2.artDesc_=(mdArt.articleDescription)
                    artEle._2.varDesc_=(mdArt.varDescription)
                  }
                  case false => /* Do nothing */
                }
              })
            }
          }
          case _ => /* Do nothing */
        }
      }
      case _ => /* Parameter is N, No need to set online art description, do nothing */
    } //end of parameter check

    artMap
  } //end of setSQArtAddlInfo     

  /**
   * To set the article additional info like art desc, sort text and size text for stock order correction article list
   */
  def setSOCArtAddlInfo[T](artLi: ListBuffer[T], con: Connection): ListBuffer[T] = {
    /* 1EGT151323 - ES MCC UFM Online article description */
    (RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES)) match {
      case true => {
        artLi.nonEmpty match {
          case true => {

            if (artLi.head.isInstanceOf[StkOrdCorrArticleEntity]) {
              val socLi = artLi.asInstanceOf[ListBuffer[StkOrdCorrArticleEntity]]
              val socLiGroup = socLi.groupBy(_.ordDay)
              socLiGroup.foreach(grpEle => {
                //val mdArts = RootApp.proxyMD.getArticleInfoMap(grpEle._1).values
                grpEle._2.foreach(resArt => {
                  val mdArts = RootApp.proxyMD.getArticleInfoMap(grpEle._1, resArt.avg, con).values
                  mdArts.filter(_.avg == resArt.avg).nonEmpty match {
                    case true => {
                      val mdArt = mdArts.filter(_.avg == resArt.avg).head
                      resArt.artDesc_=(mdArt.articleDescription)
                    }
                    case false => /* Do nothing */
                  }
                })
              })

            }
          }
          case _ => /* Do nothing */
        }
      }
      case _ => /* Parameter is N, No need to set online art description, do nothing */
    } //end of parameter check

    artLi
  } //end of setSQArtAddlInfo     

  /**
   * To set the article additional info like art desc, sort text and size text for stock order correction article list
   */
  def setDSDArtAddlInfo[T](artLi: ListBuffer[T], ordDay: Date, con: Connection): ListBuffer[T] = {
    /* 1EGT151323 - ES MCC UFM Online article description */
    (RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES)) match {
      case true => {
        artLi.nonEmpty match {
          case true => {

            if (artLi.head.isInstanceOf[DSDOrdEntity]) {
              val socLi = artLi.asInstanceOf[ListBuffer[DSDOrdEntity]]
              socLi.foreach(ele => {
                //val mdArts = RootApp.proxyMD.getArticleInfoMap(grpEle._1).values
                val mdArts = RootApp.proxyMD.getArticleInfoMap(ordDay, ele.avg, con).values
                mdArts.filter(_.avg == ele.avg).nonEmpty match {
                  case true => {
                    val mdArt = mdArts.filter(_.avg == ele.avg).head
                    ele.artDesc_=(mdArt.articleDescription)
                  }
                  case false => /* Do nothing */
                }
              })

            }
          }
          case _ => /* Do nothing */
        }
      }
      case _ => /* Parameter is N, No need to set online art description, do nothing */
    } //end of parameter check

    artLi
  } //end of setDSDArtAddlInfo 

  /**
   * To set the article additional info like art desc, sort text and size text for project article list
   */
  def setProjectArtAddlInfo[T](artLi: ListBuffer[T], proEnty: ProjectEntity, con: Connection): ListBuffer[T] = {
    
    /* 1EGT151323 - ES MCC UFM Online article description */
    //    (RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES)) match {
    //      case true => {
    artLi.nonEmpty match {
      case true => {
        if (artLi.head.isInstanceOf[ProjectArtEntity]) {
          log.info("Called setProjectArtAddlInformation method")
          val proLi = artLi.asInstanceOf[ListBuffer[ProjectArtEntity]]
          //If project is closed then MD data getting based on project article validity 		  
          val proValidity = if (proEnty.status == RootAppConstants.CLOSED) (new Date(), true)
          else if (proEnty.validFrom.after(DateUtil.today)) (proEnty.validFrom, false)
          else (new Date(), false)

            //  QC26325
            val mdArts = RootApp.proxyMD.getArticleInfoMap().values.toList
            mdArts.filter((art: ArticleInfoEntity) => !proLi.find(art.avg == _.avg).isEmpty)
            proLi.foreach(ele => {
              // QC26325
              //val mdArts = RootApp.proxyMD.getArticleInfoMap(ele.validFrom, ele.avg, con).values
              mdArts.filter(_.avg == ele.avg).nonEmpty match {
                case true => {
                  val mdArt = mdArts.filter(_.avg == ele.avg).head
                  if (RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES)) {
                    ele.artDesc_=(mdArt.articleDescription)
                  }
                  ele.cbb_=(mdArt.cntBundle)
                  ele.subsysNo_=(mdArt.subSysNr)
                }
                case false => {
                  var refDate = if(ele.validFrom != null && DateUtil.isFutureDate(ele.validFrom))ele.validFrom else DateUtil.today
                  var prst: PreparedStatement = null
                  var rs: java.sql.ResultSet = null
                  try {
                    prst = con.prepareStatement(artInfoQry.toString())
                   
                    prst.setDate(1, DateUtil.toSqlDate(refDate))
                    prst.setInt(2, ele.artNo)
                    prst.setInt(3, ele.varNo)
                    prst.setInt(4, ele.gebiNo)
                    prst.setDate(5, DateUtil.toSqlDate(refDate))
                    prst.setDate(6, DateUtil.toSqlDate(refDate))
                    prst.setDate(7, DateUtil.toSqlDate(refDate))
                    rs = prst.executeQuery()

                    while (rs.next()) {
                      ele.cbb_=(rs.getInt("content_bundle"))
                      ele.subsysNo_=(rs.getInt("subsys"))
                    }
                  } catch {
                    case sqlE: SQLException => {
                      log.error("setArticleInfo  failed:" , sqlE)
                      throw sqlE
                    }
                    case e: Exception => {
                      log.error("setArticleInfo  failed:" ,  e)
                      throw e
                    }
                  } finally {
                     if(rs != null) rs.close()
                    if(prst != null) prst.close()
                   
                  
                  } //end of try
                }
              } // end  setArticleInfo
            
            })
        }
      }
      case false =>
 
   }
    artLi
    
  } //end of setProjectArtAddlInfo 
val artInfoQry = """
                        select 
              art.gebi content_bundle 
            ,ZB150K01.getSubsysNr(art.art_nr, art.var, art.gebi_nr,?, vl.hier_lfd)  subsys 
            from zb_artikel_view  art, zb_vl vl 
            where  1=1
            and rownum  = 1 
            and vl.kz_aktiv = 1 and vl.sub_in_hier_lfd is null 
            and art.art_nr  = ?
            and art.var     = ?
            and art.gebi_nr = ?
              and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
                  and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
                  and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
            """

  

 
} // end of companion object 

class ArticleAdditionalInfoUtil {
}