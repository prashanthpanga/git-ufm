package net.metrosystems.ufm.orderimport.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.util.MSAjaxSettings.convert
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.orderimport.OIScreen
import net.metrosystems.ufm.orderimport.entity.OICUDGlue
import net.metrosystems.ufm.orderimport.entity.OIEntity
import net.metrosystems.ufm.orderimport.entity.OIHolidayEntity
import net.metrosystems.ufm.orderimport.entity.OIInfoEntity
import net.metrosystems.ufm.orderimport.entity.OIReadGlue
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import java.util.Date
import org.apache.wicket.markup.html.WebMarkupContainer

class OIHolidayPanel(id: String, modal: ModalWindow, ms: OIScreen, sdr: OIInfoEntity) extends Panel(id) {
  val dateFormat = ms.rootSession.dateFormat
  var okFlag = true
  var pageSize = 5
  var doCallNextButton = false
  def getDoCallNextButton() = doCallNextButton
  var finalResult: ListBuffer[OIEntity] = new ListBuffer[OIEntity]()
  var oiREADGlue: OIReadGlue = null
  var oicudglue: OICUDGlue = null
  var filterEnty = ms.getFilterEntity()
  filterEnty.osDelDayCheck = sdr.isOSCheck
  
  var articles: ListBuffer[OIEntity] = new ListBuffer[OIEntity]()
  var articlesStoc: ListBuffer[OIEntity] = new ListBuffer[OIEntity]()
  
  def getOIReadGlue = {
    if (oiREADGlue == null) oiREADGlue = new OIReadGlue(Option(filterEnty))
    oiREADGlue
  } //end of getOIReadGlue
  
  def getOICUDGlue = {
    if (oicudglue == null) oicudglue = new OICUDGlue(Option(filterEnty))
    oicudglue
  }

  var showRushData: Boolean = false
  var showDsdData: Boolean = false
  var showStocData: Boolean = false
  var showStkDisCurData: Boolean = false
  var showStkDisFtrData: Boolean = false

  try {
    articles = getOIReadGlue.getChangedDateInfo(sdr, ms.yellowPanel.vPuar.toInt, DateUtil.toSqlDate(ms.yellowPanel.vOrderDay)).map(ele => {
      ele.notChangedDeldate = ele.delDay
      ele
    })
  } catch {
    case e: Throwable => log.error("getChangedDateInfo failed:", e)
  }
  
   try {
    articlesStoc = getOIReadGlue.getChangedDateInfoStock(sdr, ms.yellowPanel.vPuar.toInt, DateUtil.toSqlDate(ms.yellowPanel.vOrderDay)).map(ele => {
      ele.notChangedDeldate = ele.delDay
      ele
    }).filter { ele => ele.processType == 1 }
  } catch {
    case e: Throwable => log.error("getChangedDateInfoStock failed:", e)
  }
  
   articles.++=(articlesStoc)
  
  val oiArtFuncRUSH = (liSQEnty: ListBuffer[OIEntity]) => liSQEnty.filter(ele => ((ele.processType == 4) && ele.ProposedDate != null) || ((ele.processType == 4 && sdr.isOSCheck && (!DateUtil.isSameDay(ele.delDay, ele.osCalDate))))).groupBy { ele => (ele.delDay, ele.suppNo, ele.dcNr, ele.projID) }
  val oiArtFuncDSD = (liSQEnty: ListBuffer[OIEntity]) => liSQEnty.filter(ele => ((ele.processType == 5) && ele.ProposedDate != null)  || ((ele.processType == 5 && sdr.isOSCheck && (!DateUtil.isSameDay(ele.delDay, ele.osCalDate))))&&(ele.osCalDate !=null)).groupBy { ele => (ele.delDay, ele.suppNo, ele.dcNr, ele.projID) }
  val oiArtFuncSTOC = (liSQEnty: ListBuffer[OIEntity]) => liSQEnty.filter(ele => ((ele.processType == 1) && ele.dcHolidayDate != null)).groupBy { ele => (ele.delDay, ele.suppNo, ele.dcNr, ele.projID) }
  val oiArtFuncStocDistCur = (liSQEnty: ListBuffer[OIEntity]) => liSQEnty.filter(ele => ((ele.processType == 2) && ele.ProposedDate != null)).groupBy { ele => (ele.delDay, ele.suppNo, ele.dcNr, ele.projID) }
  val oiArtFuncStocDistFtr = (liSQEnty: ListBuffer[OIEntity]) => liSQEnty.filter(ele => ((ele.processType == 3) && ele.ProposedDate != null)).groupBy { ele => (ele.delDay, ele.suppNo, ele.dcNr, ele.projID) }

  def funArt(liSQEnty: ListBuffer[OIEntity]): Map[(java.util.Date, Option[Int], Int, Long), ListBuffer[OIEntity]] = {
    liSQEnty.filter(_.processType == 4).groupBy { ele => (ele.delDay, ele.suppNo, ele.dcNr, ele.projID) }
  }

  val articlesFunRUSH = oiArtFuncRUSH(articles)
  val articlesFunDSD = oiArtFuncDSD(articles)
  val articlesFunSTOC = oiArtFuncSTOC(articles)
  val articlesFunStocDistCur = oiArtFuncStocDistCur(articles)
  val articlesFunStocDistFtr = oiArtFuncStocDistFtr(articles)

  val listRUSH = articlesFunRUSH.map { ele =>
    {
      transformer(ele._1._1, ele._1._2, ele._1._3, ele._1._4, ele._2)
    }

  }.toList

  val listDSD = articlesFunDSD.map { ele =>
    {
      transformer(ele._1._1, ele._1._2, ele._1._3, ele._1._4, ele._2)
    }

  }.toList
  
    val listSTOC = articlesFunSTOC.map { ele =>
    {
      transformer(ele._1._1, ele._1._2, ele._1._3, ele._1._4, ele._2)
    }

  }.toList
  
    val listStocDistCur = articlesFunStocDistCur.map { ele =>
    {
      transformer(ele._1._1, ele._1._2, ele._1._3, ele._1._4, ele._2)
    }

  }.toList
  
    val listStocDistFtr = articlesFunStocDistFtr.map { ele =>
    {
      transformer(ele._1._1, ele._1._2, ele._1._3, ele._1._4, ele._2)
    }

  }.toList  


  def transformer(storeDate: java.util.Date, supNo: Option[Int], dcNr: Int, projId: Long, oiList: ListBuffer[OIEntity]): OIHolidayEntity = {
    val enty = OIHolidayEntity(0, storeDate, oiList.head.ProposedDate, dcNr, new java.util.Date, oiList.head.dcCalDate, supNo.getOrElse(0))
    try {
      if (oiList.head.osCalDate != null) {
        enty.oscalDelDay_=(oiList.head.osCalDate)
      } else enty.oscalDelDay_=(null)
      if ((oiList.head.processType == 4 && oiList.head.osChkVal == 1) || ((oiList.head.processType == 5 && oiList.head.osChkVal == 1)&&(oiList.head.osCalDate != null))) {
        enty.isSelect_=("3")
      } else if (oiList.head.processType == 1) {
        enty.isSelect_=("1")
      } else enty.isSelect_=("2")

      enty.notchangedDeldate = storeDate
      enty.sids = oiList.map(_.sid).distinct.mkString(",")
      enty.projId = projId
      enty.processType = (oiList.head.processType)

    } catch {
      case e: Throwable => log.error("transformer failed:", e)
    }
    enty
  }

  var masterList: List[OIHolidayEntity] = List()

  val form = new Form("oIDelDayForm")
  form.setOutputMarkupId(true)
  add(form)

  val oIDelDayFormRushData = new WebMarkupContainer("oIDelDayFormRushData") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showRushData)
    }
  } //end of oIDelDayFormRushData  
  oIDelDayFormRushData.setOutputMarkupId(true)
  oIDelDayFormRushData.setOutputMarkupPlaceholderTag(true)
  form.add(oIDelDayFormRushData)

  val oIDelDayFormDsdData = new WebMarkupContainer("oIDelDayFormDsdData") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showDsdData)
    }
  } //end of oIDelDayFormDsdData  
  oIDelDayFormDsdData.setOutputMarkupId(true)
  oIDelDayFormDsdData.setOutputMarkupPlaceholderTag(true)
  form.add(oIDelDayFormDsdData)
  
  val oIDelDayFormStocData = new WebMarkupContainer("oIDelDayFormStocData") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showStocData)
    }
  } //end of oIDelDayFormStocData  
  oIDelDayFormStocData.setOutputMarkupId(true)
  oIDelDayFormStocData.setOutputMarkupPlaceholderTag(true)
  form.add(oIDelDayFormStocData)
  
  val oIDelDayFormStocDisCurData = new WebMarkupContainer("oIDelDayFormStocDisCurData") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showStkDisCurData)
    }
  } //end of oIDelDayFormStocDisCurData  
  oIDelDayFormStocDisCurData.setOutputMarkupId(true)
  oIDelDayFormStocDisCurData.setOutputMarkupPlaceholderTag(true)
  form.add(oIDelDayFormStocDisCurData)

  val oIDelDayFormStocDisFtrData = new WebMarkupContainer("oIDelDayFormStocDisFtrData") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showStkDisFtrData)
    }
  } //end of oIDelDayFormStocDisFtrData  
  oIDelDayFormStocDisFtrData.setOutputMarkupId(true)
  oIDelDayFormStocDisFtrData.setOutputMarkupPlaceholderTag(true)
  form.add(oIDelDayFormStocDisFtrData)

  if (listRUSH != null && !listRUSH.isEmpty) {
    val ordersPanelRush = new OIDeldayHolidayPanel("deldayinfopanelRush", modal, ms, sdr, listRUSH)
    oIDelDayFormRushData.add(ordersPanelRush)
    this.showRushData = true
  }

  if (listDSD != null && !listDSD.isEmpty) {
    val ordersPanelDSD = new OIDeldayHolidayPanel("deldayinfopanelDsd", modal, ms, sdr, listDSD)
    oIDelDayFormDsdData.add(ordersPanelDSD)
    this.showDsdData = true
  }

  if (listSTOC != null && !listSTOC.isEmpty) {
    val ordersPanelStoc = new OIDeldayHolidayPanel("deldayinfopanelStoc", modal, ms, sdr, listSTOC)
    oIDelDayFormStocData.add(ordersPanelStoc)
    this.showStocData = true
  }

  if (listStocDistCur != null && !listStocDistCur.isEmpty) {
    val ordersPanelStocDisCur = new OIDeldayHolidayPanel("deldayinfopanelStocDisCur", modal, ms, sdr, listStocDistCur)
    oIDelDayFormStocDisCurData.add(ordersPanelStocDisCur)
    this.showStkDisCurData = true
  }

  if (listStocDistFtr != null && !listStocDistFtr.isEmpty) {
    val ordersPanelStocDisFtr = new OIDeldayHolidayPanel("deldayinfopanelStocDisFtr", modal, ms, sdr, listStocDistFtr)
    oIDelDayFormStocDisFtrData.add(ordersPanelStocDisFtr)
    this.showStkDisFtrData = true
  }

   var isFromOK = false

  var unchangedDate: java.util.Date = new java.util.Date
  var errorList: ListBuffer[String] = new ListBuffer[String]()

  val okSubmitLinkMSCSettings = (MSCompSettings(() => true, () => okFlag))

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      doOnExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})(okSubmitLinkMSCSettings)

  def doOnExecute(target: AjaxRequestTarget) = {
    try {
      if (listRUSH != null && !listRUSH.isEmpty) {
        listRUSH.foreach { mele =>
          var lst = articlesFunRUSH.get(mele.notchangedDeldate, Option(mele.supNo), mele.dcNo, mele.projId).get
          if (mele.isSelect == "1") {
            lst = lst.map { ele =>
              {
                ele.dcCalDate = mele.recalculatedDCDelday
                ele
              }
            }

            val articles = getOIReadGlue.updCalDcDeldate(sdr.execId, lst, mele.notchangedDeldate)
            val updatedArticles = getOIReadGlue.updDeldate(sdr.execId, lst, mele.notchangedDeldate)
            finalResult.++=(
              lst)
          } else if (mele.isSelect == "2") {
            lst = lst.map { ele =>
              {
                ele.delDay = mele.recalculatedStDelday
                ele.dcCalDate = mele.recalculatedDCDelday
                ele
              }
            }
            val articles = getOIReadGlue.updCalDcDeldate(sdr.execId, lst, mele.notchangedDeldate)
            val updatedArticles = getOIReadGlue.updDeldate(sdr.execId, lst, mele.notchangedDeldate)
            finalResult.++=(lst)
          } else {
            lst = lst.map { ele =>
              {
                ele.delDay = mele.oscalDelDay
                ele.dcCalDate = mele.recalculatedDCDelday
                ele
              }
            }
            val articles = getOIReadGlue.updCalDcDeldate(sdr.execId, lst, mele.notchangedDeldate)
            val updatedArticles = getOIReadGlue.updDeldate(sdr.execId, lst, mele.notchangedDeldate)
            finalResult.++=(lst)
          }
        }

      }

      if (listDSD != null && !listDSD.isEmpty) {
        listDSD.foreach { mele =>
          var lst = articlesFunDSD.get(mele.notchangedDeldate, Option(mele.supNo), mele.dcNo, mele.projId).get
          if (mele.isSelect == "1") {
            lst = lst.map { ele =>
              {
                ele.delDay = mele.stDelday
                ele.dcCalDate = null
                ele
              }
            }

            val articles = getOIReadGlue.updCalDcDeldate(sdr.execId, lst, mele.notchangedDeldate)
            val updatedArticles = getOIReadGlue.updDsdDeldate(sdr.execId, lst, mele.notchangedDeldate)
            finalResult.++=(
              lst)
          } else if (mele.isSelect == "2") {
            lst = lst.map { ele =>
              {
                ele.delDay = mele.recalculatedStDelday
                ele.dcCalDate = null
                ele
              }
            }
            val articles = getOIReadGlue.updCalDcDeldate(sdr.execId, lst, mele.notchangedDeldate)
            val updatedArticles = getOIReadGlue.updDsdDeldate(sdr.execId, lst, mele.notchangedDeldate)
            finalResult.++=(lst)
          } else {
            lst = lst.map { ele =>
              {
                ele.delDay = mele.oscalDelDay
                ele.dcCalDate = null
                ele
              }
            }
            val articles = getOIReadGlue.updCalDcDeldate(sdr.execId, lst, mele.notchangedDeldate)
            val updatedArticles = getOIReadGlue.updDsdDeldate(sdr.execId, lst, mele.notchangedDeldate)
            finalResult.++=(lst)
          }
         
        }
      }

      if (listSTOC != null && !listSTOC.isEmpty) {
        listSTOC.foreach { mele =>
          var lst = articlesFunSTOC.get(mele.notchangedDeldate, Option(mele.supNo), mele.dcNo, mele.projId).get
          if (mele.isSelect == "1") {
            lst = lst.map { ele =>
              {
                ele.delDay = mele.recalculatedDCDelday
                ele.dcCalDate = mele.recalculatedDCDelday
                ele
              }
            }
            val updatedArticles = getOIReadGlue.updDeldate(sdr.execId, lst, mele.notchangedDeldate)
            val articles = getOIReadGlue.updCalDcDeldate(sdr.execId, lst, mele.notchangedDeldate)
            finalResult.++=(lst)
          } 
        }
      }

      if (listStocDistCur != null && !listStocDistCur.isEmpty) {
        listStocDistCur.foreach { mele =>
          var lst = articlesFunStocDistCur.get(mele.notchangedDeldate, Option(mele.supNo), mele.dcNo, mele.projId).get
          if (mele.isSelect == "1") {
            lst = lst.map { ele =>
              {
                ele.delDay = mele.stDelday
                ele.dcCalDate = mele.recalculatedDCDelday
                ele
              }
            }
            val updatedArticles = getOIReadGlue.updStkDistDeldate(sdr.execId, lst, mele.notchangedDeldate)
            val articles = getOIReadGlue.updSDCalDcDeldate(sdr.execId, lst, mele.notchangedDeldate)
            finalResult.++=(lst)
          } else {
            lst = lst.map { ele =>
              {
                ele.delDay = mele.recalculatedStDelday
                ele.dcCalDate = mele.recalculatedDCDelday
                ele
              }
            }
            val updatedArticles = getOIReadGlue.updStkDistDeldate(sdr.execId, lst, mele.notchangedDeldate)
            val articles = getOIReadGlue.updSDCalDcDeldate(sdr.execId, lst, mele.notchangedDeldate)
            finalResult.++=(lst)
          }
        }

      }

      if (listStocDistFtr != null && !listStocDistFtr.isEmpty) {
        listStocDistFtr.foreach { mele =>
          var lst = articlesFunStocDistFtr.get(mele.notchangedDeldate, Option(mele.supNo), mele.dcNo, mele.projId).get
          if (mele.isSelect == "1") {
            lst = lst.map { ele =>
              {
                ele.delDay = mele.stDelday
                ele.dcCalDate = mele.recalculatedDCDelday
                ele
              }
            }
            val updatedArticles = getOIReadGlue.updStkDistDeldate(sdr.execId, lst, mele.notchangedDeldate)
            val articles = getOIReadGlue.updSDCalDcDeldate(sdr.execId, lst, mele.notchangedDeldate)
            finalResult.++=(lst)
          } else {
            lst = lst.map { ele =>
              {
                ele.delDay = mele.recalculatedStDelday
                ele.dcCalDate = mele.recalculatedDCDelday
                ele
              }
            }
            val updatedArticles = getOIReadGlue.updStkDistDeldate(sdr.execId, lst, mele.notchangedDeldate)
            val articles = getOIReadGlue.updSDCalDcDeldate(sdr.execId, lst, mele.notchangedDeldate)
            finalResult.++=(lst)
          }
        }

      }

      def getCheck(article: OIEntity) = {
        if (!sdr.isOSCheck) true else {
          if ((article.processType != 4) || (article.processType != 5)) true
          else if (DateUtil.isSameDay(article.notChangedDeldate, article.osCalDate)) true
          else false
        }
      }
      
      finalResult.++=(articles.filter(ele => ((ele.ProposedDate == null ) && getCheck(ele))))
      
      val processStatus = getOICUDGlue.processQtyDist(sdr.execId, finalResult.distinct, ms.MoqPermap)
      processStatus match {
        case 0 => {
          getOICUDGlue.updFileLoadStatus(sdr.execId, RootAppConstants.STATUS_DONE)
          log.info("Process articles operation is success")
        }

        case x => {
          getOICUDGlue.updFileLoadStatus(sdr.execId, RootAppConstants.STATUS_TERMINATE)
          log.error("Process articles operation is failed with error code:" + x)

        }
      }
    } catch {
      case e: Throwable => log.error("doOnExecute failed:", e)
    }
    target.add(ms.oiPanel.mainwmc)
    target.add(ms.oiPanel)
    modal.close(target)
  }

  /** Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      // onAbort(target)
      log.debug("cancel button clicked  the dc Deldate on unchanged date:" + unchangedDate)
      modal.close(target)
      target.add(form)
    },
    (target: AjaxRequestTarget) => {
    })

  form.add(lnk)
  form.add(okSubmitLink)
} //end of OIHolidayPanel