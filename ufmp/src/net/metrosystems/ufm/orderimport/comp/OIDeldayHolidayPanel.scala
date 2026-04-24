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
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
class OIDeldayHolidayPanel(id: String, modal: ModalWindow, ms: OIScreen, sdr: OIInfoEntity, masterList1: List[OIHolidayEntity]) extends Panel(id) {
  val dateFormat = ms.rootSession.dateFormat
  var okFlag = true
  var pageSize = 5
  var doCallNextButton = false
  def getDoCallNextButton() = doCallNextButton
  var finalResult: ListBuffer[OIEntity] = new ListBuffer[OIEntity]()
  var filterEnty = ms.getFilterEntity()
  filterEnty.osDelDayCheck = sdr.isOSCheck
  var articles: ListBuffer[OIEntity] = new ListBuffer[OIEntity]()
  var masterList: List[OIHolidayEntity] = List()

  var _masterList = new ListBuffer[OIHolidayEntity]()

  _masterList.++=(masterList1)

  var selEnty: OIHolidayEntity = if (!_masterList.isEmpty) _masterList.head else OIHolidayEntity(1, new Date, new Date, 1, new Date, new Date, 1)

  val form = new Form("deldayinfopanelForm")
  form.setOutputMarkupId(true)
  add(form)

  var ordTyp = new StringBuffer()

  selEnty.processType match {
    case 1 => {
      val params = HashMap("orderType" -> "STOCK")
      ordTyp.append(ms.getKeyValue("orderType", params))
    }
    case 2 => {
      val params = HashMap("orderType" -> "STOCK-DISTRIBUTION CURRENT")
      ordTyp.append(ms.getKeyValue("orderType", params))
    }
    case 3 => {
      val params = HashMap("orderType" -> "STOCK-DISTRIBUTION FUTURE")
      ordTyp.append(ms.getKeyValue("orderType", params))
    }
    case 4 => {
      val params = HashMap("orderType" -> "BBXD-RUSH")
      ordTyp.append(ms.getKeyValue("orderType", params))
    }
    case 5 => {
      val params = HashMap("orderType" -> "DSD")
      ordTyp.append(ms.getKeyValue("orderType", params))
    }
  }
  form add (MSLabel("ordType", VarModel(ordTyp)))

  // create Header Information 
  var linkMap = ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();
  form add createIndicatingAjaxLink("stIdLnk", linkMap)
  form add createIndicatingAjaxLink("supNoLnk", linkMap)
  form add createIndicatingAjaxLink("dcNoLnk", linkMap)
  form add createIndicatingAjaxLink("calDCDelDate", linkMap)

  var ldv = new ListDataProvider[OIHolidayEntity](_masterList)

  val headgroup = MSAjaxRadioGroup("headsupRadioGrp", VarModel(selEnty.isSelect, selEnty.isSelect_=), (target: AjaxRequestTarget) => {}, form)
  headgroup.setRenderBodyOnly(false)
  headgroup.setOutputMarkupId(true)
  
//  var isAllSelected = false
  
  val headgivenRadioBtn = MSAjaxRadioButton("givenDelDate", VarModel("1"), (target: AjaxRequestTarget) => {}, headgroup)(MSCompSettings(()=> false, ()=> false))
  
 /*   val headgivenRadioBtn = MSAjaxRadioButton("givenDelDate", VarModel(isAllSelected, (bool: Boolean) =>
    {
      isAllSelected_=(bool); _masterList.foreach(_.headSel_=(isAllSelected))
      if (_masterList != null) {
        _masterList.foreach(_.selected_=("1"))
        if (selEnty.processType != 5) selEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(selEnty.stDelday, selEnty.dcNo.toInt)
      }
    }), (target: AjaxRequestTarget) => { log.debug("headcheck" + isAllSelected); target add form }, form)*/

  /*val headholidayRadioBtn = MSAjaxRadioButton("calDelDate", VarModel("2"), (target: AjaxRequestTarget) => {}, headgroup)(MSCompSettings(() => false, () => ((selEnty.processType == 4 || selEnty.processType == 5) && (_masterList.exists { _.recalculatedStDelday != null }))))
  val headOsRadioBtn = MSAjaxRadioButton("osCalDelDay", VarModel("3"), (target: AjaxRequestTarget) => {}, headgroup)(MSCompSettings(() => false, () => ((selEnty.processType == 4 && sdr.isOSCheck) || (selEnty.processType == 5 && sdr.isOSCheck))))
*/
  val headholidayRadioBtn = MSAjaxRadioButton("calDelDate", VarModel("2"), (target: AjaxRequestTarget) => {}, headgroup)(MSCompSettings(() => false, () => false))
  val headOsRadioBtn = MSAjaxRadioButton("osCalDelDay", VarModel("3"), (target: AjaxRequestTarget) => {}, headgroup)(MSCompSettings(() => false, () => false))

  headgivenRadioBtn.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      log.info("Selected supplier is ..." + selEnty.toString())
      if (selEnty != null) {
        selEnty.isSelect_=("1")
        _masterList.map { ele => ele.isSelect_=("1") }
        target.add(headgroup)
        target.add(form)
        log.info("Selected supplier is ..." + _masterList.toString())
      }
    }
  })

  headholidayRadioBtn.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      log.info("Selected supplier is ..." + selEnty.toString())
      if (selEnty != null) {
        selEnty.isSelect_=("2")
        _masterList.map { ele => ele.isSelect_=("2") }
        target.add(headgroup)
        target.add(form)
        log.info("Selected supplier is ..." + _masterList.toString())
      }
    }
  })

  headOsRadioBtn.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      log.info("Selected supplier is ..." + selEnty.toString())
      if (selEnty != null) {
        selEnty.isSelect_=("3")
        _masterList.map { ele => ele.isSelect_=("3") }
        target.add(headgroup)
        target.add(form)
        log.info("Selected supplier is ..." + _masterList.toString())
      }
    }
  })

  form.add(headgroup)

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {

    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true
    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        // Clear the master list 
        masterList = Nil; masterList.++=(_masterList.toList);
        _masterList.clear();
        var sortingAlg = this.getId() match {
          case ("stIdLnk") if ascendingSort => (a1: OIHolidayEntity, a2: OIHolidayEntity) => if (a1.dcNo < a2.dcNo) true else false
          case ("stIdLnk") => (a1: OIHolidayEntity, a2: OIHolidayEntity) => if (a1.dcNo > a2.dcNo) true else false
          case ("calDCDelDate") if ascendingSort => (a1: OIHolidayEntity, a2: OIHolidayEntity) => RootApp.dateTimeFormat.parse((DateUtil.getDisplayDate(a1.recalculatedDCDelday))).after(RootApp.dateTimeFormat.parse(DateUtil.getDisplayDate(a2.recalculatedDCDelday)))
          case ("calDCDelDate") => (a1: OIHolidayEntity, a2: OIHolidayEntity) => RootApp.dateTimeFormat.parse((DateUtil.getDisplayDate(a2.recalculatedDCDelday))).after(RootApp.dateTimeFormat.parse(DateUtil.getDisplayDate(a1.recalculatedDCDelday)))
          case ("supNoLnk") if ascendingSort => (a1: OIHolidayEntity, a2: OIHolidayEntity) => if (a1.supNo < a2.supNo) true else false
          case ("supNoLnk") => (a1: OIHolidayEntity, a2: OIHolidayEntity) => if (a1.supNo > a2.supNo) true else false
          case ("dcNoLnk") if ascendingSort => (a1: OIHolidayEntity, a2: OIHolidayEntity) => if (a1.dcNo < a2.dcNo) true else false
          case ("dcNoLnk") => (a1: OIHolidayEntity, a2: OIHolidayEntity) => if (a1.dcNo > a2.dcNo) true else false
          case _ => (a1: OIHolidayEntity, a2: OIHolidayEntity) => true
        } //end of match

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))
        // tell the AJAX request target to render the container anew 
        target.add(form)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  val stockDcDataView = new DataView[OIHolidayEntity]("storeList", ldv) {
    val serialVersionUID = 1L

    @Override
    def populateItem(entity: Item[OIHolidayEntity]) {
      //Reassign the page size, if user changes the page size 
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      val rowWmc = new RowWMC("wmc2", entity)
      rowWmc.setOutputMarkupId(true)
      val supRsltEnty = entity.getModelObject()

      rowWmc add (MSLabel("sids", VarModel(supRsltEnty.sids)))

      val group = MSAjaxRadioGroup("bodysupRadioGrp", VarModel(supRsltEnty.isSelect, supRsltEnty.isSelect_=), (target: AjaxRequestTarget) => {}, rowWmc)

      val givendtRadioBtn = MSAjaxRadioButton("givenDelDatebody", VarModel("1"), (target: AjaxRequestTarget) => {}, group)
      var givenDate = MSRichDateTextField("givenDelDatetxt", VarModel(supRsltEnty.stDelday, supRsltEnty.stDelday_=))(MSCompSettings(() => true, () => false))
      group.add(givenDate)

      val holidaydtRadioBtn = MSAjaxRadioButton("calDelDatebody", VarModel("2"), (target: AjaxRequestTarget) => {}, group)(MSCompSettings(() => true, () => ((supRsltEnty.processType == 4 || supRsltEnty.processType == 5 || supRsltEnty.processType == 2 || supRsltEnty.processType == 3) && (_masterList.exists { _.recalculatedStDelday != null }))))
      var hCalcDate = MSRichDateTextField("calDelDatebodytxt", VarModel(supRsltEnty.recalculatedStDelday, supRsltEnty.recalculatedStDelday_=))(MSCompSettings(() => true, () => ((supRsltEnty.processType == 4 || supRsltEnty.processType == 5 || supRsltEnty.processType == 2 || supRsltEnty.processType == 3) && (_masterList.exists { _.recalculatedStDelday != null }))))
      group.add(hCalcDate) // HolidayDelDaybodytxt
      
      val osdtRadioBtn = MSAjaxRadioButton("osCalDelDaybody", VarModel("3"), (target: AjaxRequestTarget) => {}, group)(MSCompSettings(() => true, () => ((supRsltEnty.processType == 4 && sdr.isOSCheck) || ((supRsltEnty.processType == 5 && sdr.isOSCheck) && (supRsltEnty.oscalDelDay!=null)))))
      var osCalDate = MSRichDateTextField("osCalDelDaybodytxt", VarModel(supRsltEnty.oscalDelDay, supRsltEnty.oscalDelDay_=))(MSCompSettings(() => true, () => ((supRsltEnty.processType == 4 && sdr.isOSCheck) || (supRsltEnty.processType == 5 && sdr.isOSCheck) && (supRsltEnty.oscalDelDay!=null))))
      group.add(osCalDate) // osCalDelDaybodytxt
      
      var calDcDelDate = MSRichDateTextField("calDCDelDatebodytxt", VarModel(supRsltEnty.recalculatedDCDelday, supRsltEnty.recalculatedDCDelday_=))(MSCompSettings(() => true, () => (!(supRsltEnty.processType == 5))))
      rowWmc.add(calDcDelDate) //CalDCDelDaybodytxt
      
      var holi_oldValue = VarModel(hCalcDate.getModel.getObject).getPreviousObject
      var os_oldValue = VarModel(osCalDate.getModel.getObject).getPreviousObject

      hCalcDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget): Unit = {
          log.info("Selected supplier is ..." + supRsltEnty.toString())

          if ((supRsltEnty != null) && (supRsltEnty.recalculatedStDelday.before(supRsltEnty.stDelday) || supRsltEnty.recalculatedStDelday.before(new java.util.Date))) {
            supRsltEnty.recalculatedStDelday = holi_oldValue
          }

          supRsltEnty.processType match {
            case 2|3|4 => supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.recalculatedStDelday, supRsltEnty.dcNo.toInt)
            case _ => supRsltEnty.recalculatedDCDelday = null
          }
          target.add(hCalcDate)
          target.add(calDcDelDate)
        }
      })

      osCalDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget): Unit = {
          log.info("Selected supplier is ..." + supRsltEnty.toString())
          if ((supRsltEnty != null) && (supRsltEnty.oscalDelDay.before(supRsltEnty.stDelday) || supRsltEnty.oscalDelDay.before(new java.util.Date))) {
            supRsltEnty.oscalDelDay = os_oldValue
          }
          if (supRsltEnty.processType != 5) supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.oscalDelDay, supRsltEnty.dcNo.toInt)
          target.add(osCalDate)
          target.add(calDcDelDate)
        }
      })

      calDcDelDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget): Unit = {
          log.info("Selected supplier is ..." + supRsltEnty.toString())

          if (supRsltEnty != null) {
            supRsltEnty.processType match {
              case 1 => {
                if (supRsltEnty._isSelect == "1") {
                  if (supRsltEnty.recalculatedDCDelday.before(supRsltEnty.stDelday) || supRsltEnty.recalculatedDCDelday.before(new java.util.Date)) {
                    supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.stDelday, supRsltEnty.dcNo.toInt)
                  } else
                    supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.recalculatedDCDelday, supRsltEnty.dcNo.toInt)
                }else {
                  supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.stDelday, supRsltEnty.dcNo.toInt)
                }
              }
              case _ => {
                if (supRsltEnty._isSelect == "1") {
                  if (supRsltEnty.recalculatedDCDelday.after(supRsltEnty.stDelday) || supRsltEnty.recalculatedDCDelday.before(new java.util.Date)) {
                    supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.stDelday, supRsltEnty.dcNo.toInt)
                  } else
                    supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.stDelday, supRsltEnty.dcNo.toInt)
                } else if (supRsltEnty._isSelect == "2") {
                  if (supRsltEnty.recalculatedDCDelday.after(supRsltEnty.stDelday) || supRsltEnty.recalculatedDCDelday.before(new java.util.Date)) {
                    supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.recalculatedStDelday, supRsltEnty.dcNo.toInt)
                  } else
                    supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.recalculatedStDelday, supRsltEnty.dcNo.toInt)
                } else {
                  if (supRsltEnty.recalculatedDCDelday.after(supRsltEnty.oscalDelDay) || supRsltEnty.recalculatedDCDelday.before(new java.util.Date)) {
                    supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.oscalDelDay, supRsltEnty.dcNo.toInt)
                  } else
                    supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.oscalDelDay, supRsltEnty.dcNo.toInt)
                }
              }
            }            
            target.add(calDcDelDate)
          }
        }
      })

      givendtRadioBtn.add(new AjaxEventBehavior("onchange") {
        def onEvent(target: AjaxRequestTarget): Unit = {
          log.info("Selected supplier is ..." + supRsltEnty.toString())
          if (supRsltEnty != null) {
            supRsltEnty.isSelect_=("1")
           if(supRsltEnty.processType !=5) supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.stDelday, supRsltEnty.dcNo.toInt)
            target.add(calDcDelDate)

          }
        }
      })
      holidaydtRadioBtn.add(new AjaxEventBehavior("onchange") {
        def onEvent(target: AjaxRequestTarget): Unit = {
          log.info("Selected supplier is ..." + supRsltEnty.toString())
          if (supRsltEnty != null) {
            supRsltEnty.isSelect_=("2")
            if(supRsltEnty.processType !=5) supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.recalculatedStDelday, supRsltEnty.dcNo.toInt)
            target.add(calDcDelDate)
          }
        }
      })
      osdtRadioBtn.add(new AjaxEventBehavior("onchange") {
        def onEvent(target: AjaxRequestTarget): Unit = {
          log.info("Selected supplier is ..." + supRsltEnty.toString())
          if (supRsltEnty != null) {
            supRsltEnty.isSelect_=("3")
            if(supRsltEnty.processType !=5) supRsltEnty.recalculatedDCDelday = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(supRsltEnty.oscalDelDay, supRsltEnty.dcNo.toInt)
            target.add(calDcDelDate)
          }
        }
      })

      if(!(supRsltEnty.processType == 2 || supRsltEnty.processType == 3)){
         rowWmc add (MSLabel("supNo", VarModel(supRsltEnty.supNo)))
      } else rowWmc add (MSLabel("supNo", VarModel("")))
      
      if (supRsltEnty.processType == 1 || supRsltEnty.processType == 4) {
        rowWmc add (MSLabel("dcNo", VarModel(supRsltEnty.dcNo.toString())))
      } else rowWmc add (MSLabel("dcNo", VarModel("")))
      group.setRenderBodyOnly(false)
      group.setOutputMarkupId(true)
      rowWmc.add(group);
      entity add rowWmc
    }
  }
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  stockDcDataView.setItemsPerPage(pageSize)
  form.add(stockDcDataView)

  /** Adding the supplier list pager */
  var supListPager = new MSPagingNavigatorWithSizeControl("pager", stockDcDataView, linkMap.values.toList, true,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      //doInitialize
      form.add(stockDcDataView)
      target add form
    } //end of onAjaxEvent 
  };

  supListPager.colSelectLnk.setVisibilityAllowed(false)
  form.add(supListPager)
  var isFromOK = false

  var unchangedDate: java.util.Date = new java.util.Date
  var errorList: ListBuffer[String] = new ListBuffer[String]()
  val okSubmitLinkMSCSettings = (MSCompSettings(() => true, () => okFlag))
} //end of OIHolidayPanel