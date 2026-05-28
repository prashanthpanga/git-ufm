package net.metrosystems.ufm.totalOrderAmount

import java.text.SimpleDateFormat
import java.util.Date

import org.apache.wicket.extensions.ajax.markup.html.AjaxLazyLoadPanel
import org.apache.wicket.model.ResourceModel
import org.apache.wicket.request.mapper.parameter.PageParameters

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.totalOrderAmount.glue.TotalOrderAmountSuppDateGlue
import net.metrosystems.base.util.DateUtil

//object TotalOrderAmount {
// /**
//  * !!! RESSOURCE MODEL has to be read in Companion Object  because 
//  *  a) it is not available within Class when it gets called from RootWebPage, because the Class 
//  *      will get initalized AFTER the RootWebpage
//  *  b) it is some resource, that should be read only ONCE
//  */ 
//}

class TotalOrderAmount(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  log.debug("creating TotalOrderAmount")

  // shown Title
  def pageCaption: String = { new ResourceModel("totalorderamount", "XX").getObject() }
  // Title in Browser Bar
  override def title = { new ResourceModel("totalorderamount", "XX").getObject() }

  def yellowPanel = {
    new TotalOrderAmountYellowPanel("yellowPanel", pageParam, this)
  }
  def buttonPanel = new EmptyPanel("buttonPanel")
    
  /* The lazy val is initialized on demand when first time they are used.
   * The pageParam variable calls determinePageParam method to set all the 
   * parameters that are needed for ToatalOrderAmount. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method.
   */
  lazy val pageParam = determinePageParam
  def determinePageParam = {
    /* userid is given ONLY on calls from legacy system. It will be stored in Session and removed from PageParameter
     * ( Option(rootPageParameters.get("userid")).getOrElse("").toString().size != 0)*/
//    if (Option(rootPageParameters.get("locale").toString()).getOrElse("").size != 0) {
//      val (language, country) = Option(rootPageParameters.get("locale").toString()).get.replace("_", "").splitAt(2)
//      log.debug("got Locale: Language: " + language + ", Country: " + country)
//      getSession().setLocale(new Locale(language, country))
//    } else {
//      log.error("***********Locale is not set***********")
//    }
//    if (Option(rootPageParameters.get("userid").toString()).getOrElse("").size != 0) {
//      //val sdf = new SimpleDateFormat(RootSession.dbDateFormat)
//      val session = getSession().asInstanceOf[RootSession]
//      val initialEKSG = {
//        val para = rootPageParameters.get("eksg")
//        if (para.toString() == "")
//          -9999
//        else
//          para.toInteger().intValue()
//      }
//      session.eksg_=(initialEKSG) // a negative EKSG will cause that eksg is read from DB for given user in Session
      val session = getSession().asInstanceOf[RootSession]
      var deliveryfrom = rootPageParameters.get("deliveryfrom")
      if(deliveryfrom.toString() == null || deliveryfrom.toString() == "") {
          val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
          val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => session.getEksg() }
          rootPageParameters.set("eksg", selPuar)
          rootPageParameters.set("supplier", "")
          val deliveryDay = new TotalOrderAmountSuppDateGlue().loadAll().head
          log.debug("Deliveryday: " + deliveryDay)
          rootPageParameters.set("orderday", session.dateFormat format new Date())
          if(DateUtil.isPastDate(deliveryDay)) {
            rootPageParameters.set("deliveryfrom", session.dateFormat format new Date())
            rootPageParameters.set("deliveryuntil", session.dateFormat format new Date())
          } else {
          rootPageParameters.set("deliveryfrom", session.dateFormat format deliveryDay)
          rootPageParameters.set("deliveryuntil", session.dateFormat format deliveryDay)
          }
          
          log.debug("created rootPageParameters: " + rootPageParameters)
      }
      rootPageParameters
//    } else {
//     log.debug("got rootPageParameters: " + rootPageParameters)
//     rootPageParameters
//    }

  }

  override def onInitialize() {
    super.onInitialize()
    this.menulv.setVisible(false)
    val lazypanel = new AjaxLazyLoadPanel("toapanel") {
      override def getLazyLoadComponent(id: String)= {
        val toapanel = new TotalOrderAmountPanel(id, pageParam)
        toapanel
      }
    }
    this.add(lazypanel)
  }
}