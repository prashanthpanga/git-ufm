package net.metrosystems.ufm.userroleaccess

import scala.collection.mutable.{ HashMap, ListBuffer }
import scala.collection.mutable.HashMap
import scala.collection.JavaConversions._
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.session.RootSessionGlue
import net.metrosystems.base.util.UFMLogger.log
import scala.annotation.serializable
import net.metrosystems.ufm.userroleaccess.entity.UserRoleAccessEntity
import net.metrosystems.ufm.userroleaccess.entity.PuarHeadEntity

object UserRoleAccessUtil {

  val glue = new RootSessionGlue()
  /*List of available Puars*/
 def availablePuarList = glue.getAllPuarsFrmDB.map(_.eksg.toString)
  /*List of screens for specific Role*/
  val CM = List("mainmenu_generalparameter", "mainmenu_orderscheme_main", "mainmenu_orderscheme", "mainmenu_store_groups", "mainmenu_buyingpricemaintenance", "mainmenu_palfactormaintenance","mainmenu_sellingpricemaintenance","mainmenu_pricestoregroup","menu_multi_supplier_assign", "mainmenu_projectoverview",
      "mainmenu_projectarticlexd", "mainmenu_dsdordering", "mainmenu_storeorderquantity", "masterData.ordering.selfservicestockorders.main_menu", "mainmenu_supplierassignment", "mainmenu_stock_order", "mainmenu_stock_order_corr",
      "mainmenu_stock_assignment", "mainmenu_order_maintenance", "mainmenu_order_import", "mainmenu_Reports_box", "menu_order_status", "menu_order_status_notified", "menu_order_status_ordered", "menu_order_status_open", "menu_report_generate", 
      "menu_job_control", "menu_article_orderscheme_project_info", "menu_store_order_transfer", "totalorderamount", "menu_stock_movement")
  val READ = List("mainmenu_orderscheme_main", "mainmenu_orderscheme", "mainmenu_store_groups", "mainmenu_buyingpricemaintenance", "mainmenu_palfactormaintenance","mainmenu_sellingpricemaintenance","mainmenu_pricestoregroup","menu_multi_supplier_assign",
    "mainmenu_projectoverview", "mainmenu_projectarticlexd", "mainmenu_dsdordering", "mainmenu_storeorderquantity", "masterData.ordering.selfservicestockorders.main_menu",
    "mainmenu_supplierassignment", "mainmenu_stock_order", "mainmenu_stock_order_corr", "mainmenu_stock_assignment", "mainmenu_order_maintenance",
    "mainmenu_Reports_box", "menu_order_status", "menu_order_status_notified", "menu_order_status_ordered", "menu_order_status_open", "menu_report_generate", "menu_job_control",
    "menu_article_orderscheme_project_info", "menu_store_order_transfer", "totalorderamount", "menu_stock_movement")
  val SC = List("mainmenu_orderscheme_main", "mainmenu_orderscheme", "mainmenu_store_groups", "mainmenu_buyingpricemaintenance", "mainmenu_palfactormaintenance","mainmenu_sellingpricemaintenance","mainmenu_pricestoregroup","menu_multi_supplier_assign",
    "mainmenu_projectoverview", "mainmenu_projectarticlexd", "mainmenu_dsdordering", "mainmenu_storeorderquantity", "masterData.ordering.selfservicestockorders.main_menu",
    "mainmenu_supplierassignment", "mainmenu_stock_order", "mainmenu_stock_order_corr", "mainmenu_stock_assignment", "mainmenu_order_maintenance",
    "mainmenu_Reports_box", "menu_order_status", "menu_order_status_notified", "menu_order_status_ordered", "menu_order_status_open", "menu_report_generate", "menu_job_control",
    "menu_article_orderscheme_project_info", "menu_store_order_transfer", "totalorderamount", "menu_stock_movement")
  val STORE = List("mainmenu_storeorderquantity", "masterData.ordering.selfservicestockorders.main_menu")
  val STORE2 = List("mainmenu_dsdordering", "mainmenu_storeorderquantity", "masterData.ordering.selfservicestockorders.main_menu")
  /*List of UseRoles*/
  val userRoleList = RootApp.userRole.split(',').toList.map(_.toInt)
  var userRoleMap = HashMap[String, List[String]]()
  userRoleList.foreach { ele =>
    ele match {
      case UserRole.CM     => userRoleMap.+=(UserRole.CM.toString() -> CM)
      case UserRole.READ   => userRoleMap.+=(UserRole.READ.toString() -> READ)
      case UserRole.SC     => userRoleMap.+=(UserRole.SC.toString() -> SC)
      case UserRole.STORE  => userRoleMap.+=(UserRole.STORE.toString() -> STORE)
      case UserRole.STORE2 => userRoleMap.+=(UserRole.STORE2.toString() -> STORE2)
      case UserRole.ADMIN  => userRoleMap.+=(UserRole.ADMIN.toString() -> CM)
      case _               => userRoleMap.+=(ele.toString() -> CM)
    }
  }

  /*this method creates UserRoleAccessEntity*/
  def createDisplayEntity(sName: String, screenEntityList: java.util.HashMap[String, java.util.List[String]]) = {
    val puarHeadMap = HashMap[String, List[String]]()
    screenEntityList.foreach { ele =>
      puarHeadMap.+=(ele._1 -> ele._2.toList)
    }
    (puarHeadMap).get(sName) match {
      case Some(x) => UserRoleAccessEntity(sName, true, getPuarEntites(x))
      case None    => UserRoleAccessEntity(sName, false, getPuarEntites(availablePuarList))
    }
  }
  /*To get PuarEntities*/
  def getPuarEntites(puarList: List[String]) = availablePuarList.map(ele => PuarHeadEntity(ele, puarList.contains(ele)))

  /*transform a given dispaly entities to dbEntities*/
  def transformToDBEntityFormat(displayMap: HashMap[String, List[UserRoleAccessEntity]]): java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]] = {
    var userAccessSelMap = new java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]]()
    val screenList = new java.util.HashMap[String, java.util.List[String]]()
    try {
      displayMap.foreach { ele =>
        {
          //screenList.clear
          var screenList = new java.util.HashMap[String, java.util.List[String]]()
          ele._2.groupBy(_.screenName).foreach(ele2 => screenList.put(ele2._1, ele2._2.head.puarList.filter(_.isSelected).map(_.puar)))
          userAccessSelMap.put(ele._1.toString(), screenList)
        }
      }
    } catch {
      case e: Exception => log.error("failed to create transformToDBEntity Entities")
    }
    userAccessSelMap
  }

  /*check if screen is Accesible*/
  def isScreenAccesible4User(assignedRolesList: List[Int], screenName: String, puarList: List[String], userAccessSelMap: java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]]) = {
    log.info("Start isScreenAccesible4User ...Call=> " + System.currentTimeMillis())
    var isAccesible = userAccessSelMap.filter(ele => assignedRolesList.contains(ele._1.toInt)).flatMap(_._2).filter(_._1 == screenName).flatMap(_._2).toList.distinct.intersect(puarList).size > 0
    log.info("Start isScreenAccesible4User ...Call=> " + System.currentTimeMillis())
    isAccesible
  }

  /*To get selected Puars to the screen*/
  def getscreenPuarMap(assignedRolesList: List[Int], userAccessSelMap: java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]]) = {
    val map = HashMap[String, ListBuffer[String]]()
    var dt = userAccessSelMap.filter(ele => assignedRolesList.contains(ele._1.toInt)).flatMap(_._2).groupBy(_._1).foreach(ele =>
      map.get(ele._1) match {
        case Some(x) => x.++=((ele._2.values.flatten))
        case None    => map.+=(ele._1 -> ListBuffer().++=(ele._2.values.flatten))
      })
    map
  }

  /*to Load the userAccess value on first start of application*/
  def getDefaultDBValue(): java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]] = {

    var puarlist: ListBuffer[Int] = new ListBuffer[Int]()
    var userPrefColSelMap = new java.util.HashMap[String, java.util.HashMap[String, List[String]]]()
    var transformEntities = new java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]]()
    val displayMap = HashMap[String, List[UserRoleAccessEntity]]()
    try {
      userRoleMap.foreach { role =>
        displayMap.+=(role._1 -> (role._2 map { ele =>
          createDisplayEntity(ele, new java.util.HashMap[String, java.util.List[String]]())
        }))
      }
      /*transform a given display entities to dbEntities*/
      transformEntities = transformToDBEntityFormat(displayMap)
    } catch {
      case e: Exception => log.error("failed to create getDefaultDBValue Entities")
    }
    transformEntities
  }

  /*to get DisplayList values from given dbEntities*/
  def getDisplayListValues(userPrefColSelMap: java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]]): HashMap[String, List[UserRoleAccessEntity]] = {
    import scala.collection.JavaConversions._
    val userRoleList = userPrefColSelMap.keys.toList
    val displayMap = HashMap[String, List[UserRoleAccessEntity]]()
    try {
      userPrefColSelMap.foreach { role =>
        {
          displayMap.+=(role._1 -> ((userRoleMap.get(role._1).get) map { ele => createDisplayEntity(ele, role._2) }))
        }
      }
    } catch {
      case e: Exception => log.error("failed to create getDisplayListValues Entities")
    }
    displayMap
  }
}