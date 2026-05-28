package net.metrosystems.ufm.orderschema.osdefinition.comp

import java.util.{ Calendar, Date }
import scala.annotation.{ implicitNotFound, serializable }
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.util.{ DateUtil, HolidayUtil }
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.textfield.{ MSRichDateTextField, MSRichGenTextField }
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.generalparameter.entity.SteeringParamTabGlue
import net.metrosystems.ufm.orderschema.entity.{ OSGlue, OSStoreEntity }
import net.metrosystems.ufm.orderschema.entity.OSGroupDefEntity
import net.metrosystems.ufm.orderschema.entity.OSGroupEntity
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.base.web.component.util.MSCompOnConfigure
import org.apache.wicket.AttributeModifier
import org.apache.wicket.behavior.AttributeAppender
import org.apache.wicket.Component
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.markup.head.OnLoadHeaderItem
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.util.DateUtil
import org.joda.time.Days
import org.joda.time.DateTime

object OSCalendar {
	def apply(id: String, modalStEnty: OSStoreEntity, mainScreen: OSDetailsScreen,
		selDateofWeek: Date,
		dtValidFrom: () => Date, dtValidTo: () => Date, launch_mode: String) = {
		new OSCalendar(id, VarModel(modalStEnty), mainScreen, selDateofWeek, dtValidFrom, dtValidTo, launch_mode)
	}
}

/**
 *  dtvalidfrom and to is done as function, because it can change on one of two tabbed panels!
 *  Passing a function is to ensure that the latest value is updated
 */
@serializable
class OSCalendar(id: String, val selParModel: VarModel[OSStoreEntity], mainScreen: OSDetailsScreen,
	var selDateofWeek: Date,
	dtValidFrom: () => Date, dtValidTo: () => Date, val launch_mode: String) extends Panel(id) with MSCompOnConfigure {
	require(selParModel != null)

	log.debug("OSCalendar got dtValitFrom: " + dtValidFrom())
	log.debug("OSCalendar got dtValitTo: " + dtValidTo())

	/**
	 * this takes care that odm is updated whenever calendar is displayed
	 *
	 */
	var msSettings = MSCompSettings(() => true, () => true, () => {
		odm = new TwoWeeks(selParModel.getObject, selDateofWeek,
			dtValidFrom(), dtValidTo(),mainScreen).orderDayMap
	})

	val isAddMode = launch_mode match { case mainScreen.MODE_NEW => true; case _ => false; }
	val isEditMode = launch_mode match { case mainScreen.MODE_EDIT => true; case _ => false; }
	val isDisplayMode = launch_mode match { case mainScreen.MODE_DISPLAY => true; case _ => false; }
	lazy val steeringParam = (new SteeringParamTabGlue).loadSteeringParam
	def getMainScreen = mainScreen

	val scheduleForm = new Form("SeheduleTabForm")
	this add (scheduleForm)
	scheduleForm.setOutputMarkupId(true)

	/* Create the respective containers */
	val mainWmc = new WebMarkupContainer("mainwmc")
	mainWmc.setOutputMarkupId(true)
	mainWmc.setOutputMarkupPlaceholderTag(true)
	scheduleForm.add(mainWmc)

	val oDayWMC = new WebMarkupContainer("orderDayWmc")
	oDayWMC.setOutputMarkupId(true)

	val calendarWmc = new WebMarkupContainer("calendarWmc")
	calendarWmc.setOutputMarkupId(true)
	mainWmc.add(calendarWmc)
	mainWmc.add(oDayWMC)

	/**
	 * Function to capture the check box selection events.
	 */
	val ajaxFct: (AjaxRequestTarget) => Unit = {
		(target: AjaxRequestTarget) =>
			{
				odm = new TwoWeeks(selParModel.getObject, selDateofWeek, dtValidFrom(), dtValidTo(),mainScreen).orderDayMap
				target.add(oDayWMC)
				target.add(calendarWmc)
			}
	}

	/**
	 * logic vor enabeling
	 * general LT1 is mandatory, LT2 not
	 * Textfield for special LT1 can only be selected if the corresponding Checkbox is checked
	 *
	 * if no general LT2 is given, none of the detailed LT2 checkboxes isEnabled
	 * special LT2 checkbox can only be selected, if corresponding LT1 is enabled
	 * Textfield for special LT2 can only be selected if the corresponding checkbox is checked
	 *    *
	 */
	def getMSSet(): MSCompSettings = {
		MSCompSettings(() => true,
			() => { !isDisplayMode })
	}
	def getMSSet(comp: MSAjaxCheckBox, tfMod: VarModel[String]): MSCompSettings = {
		MSCompSettings(() => true,
			() => { !isDisplayMode && comp.getModelObject() },
			() => { if (!comp.getModelObject()) tfMod.setObject("") })
	}
	
//IM21361307 BBXD orders exported to MDLS incorrectly: When the user is selecting both check boxes for LT1 and LT2 then de-select the LT1 check box
//the LT2 check box is getting disabled but not de-select and this is wrong, with this fix it will also de-select the value 	
	def getMSSet4LT2CB(comp: MSAjaxCheckBox, cbMod: VarModel[Boolean]): MSCompSettings = {
		MSCompSettings(() => true,
			() => {
				!isDisplayMode && comp.getModelObject() && selParModel.getObject._LT2 != None
			}, () => {
			  if(!isDisplayMode && !comp.getModelObject()) cbMod.setObject(false)
			})
	}
	
	def getGPMSSet(name: String): MSCompSettings = {
		var canEdit = true;
		name match {
			case "fdSat" => canEdit = steeringParam.satIsOrderDay
			case "fdSun" => canEdit = steeringParam.sunIsOrderDay
			case _ => canEdit = true
		}

		MSCompSettings(() => true, () => { !isDisplayMode && canEdit })
	}

	/* Creation of MODELS
   * VarModels are defined ahead - so they are availabel on creation of Checkboxes and the MSSettins can adapt them
   * needed to update the value of the Textfields in case that corresponding Checkbox gets disabled ...   
   */
	val bestMoModel = VarModel(selParModel.getObject.bestelltag_Mo, selParModel.getObject.bestelltag_Mo_=)
	val bestDiModel = VarModel(selParModel.getObject.bestelltag_Di, selParModel.getObject.bestelltag_Di_=)
	val bestMiModel = VarModel(selParModel.getObject.bestelltag_Mi, selParModel.getObject.bestelltag_Mi_=)
	val bestDoModel = VarModel(selParModel.getObject.bestelltag_Do, selParModel.getObject.bestelltag_Do_=)
	val bestFrModel = VarModel(selParModel.getObject.bestelltag_Fr, selParModel.getObject.bestelltag_Fr_=)
	val bestSaModel = VarModel(selParModel.getObject.bestelltag_Sa, selParModel.getObject.bestelltag_Sa_=)
	val bestSoModel = VarModel(selParModel.getObject.bestelltag_So, selParModel.getObject.bestelltag_So_=)
	// for LT2 Checkbos
	val zweiteLiMoModel = VarModel(selParModel.getObject.zweitelief_Mo, selParModel.getObject.zweitelief_Mo_=)
	val zweiteLiDiModel = VarModel(selParModel.getObject.zweitelief_Di, selParModel.getObject.zweitelief_Di_=)
	val zweiteLiMiModel = VarModel(selParModel.getObject.zweitelief_Mi, selParModel.getObject.zweitelief_Mi_=)
	val zweiteLiDoModel = VarModel(selParModel.getObject.zweitelief_Do, selParModel.getObject.zweitelief_Do_=)
	val zweiteLiFrModel = VarModel(selParModel.getObject.zweitelief_Fr, selParModel.getObject.zweitelief_Fr_=)
	val zweiteLiSaModel = VarModel(selParModel.getObject.zweitelief_Sa, selParModel.getObject.zweitelief_Sa_=)
	val zweiteLiSoModel = VarModel(selParModel.getObject.zweitelief_So, selParModel.getObject.zweitelief_So_=)
	// for LT1 Txtfiedls 
	val lz1MonModel = VarModel(selParModel.getObject.lieferzeit1_Mo, selParModel.getObject.lieferzeit1_Mo_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz1TueModel = VarModel(selParModel.getObject.lieferzeit1_Di, selParModel.getObject.lieferzeit1_Di_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz1WedModel = VarModel(selParModel.getObject.lieferzeit1_Mi, selParModel.getObject.lieferzeit1_Mi_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz1ThuModel = VarModel(selParModel.getObject.lieferzeit1_Do, selParModel.getObject.lieferzeit1_Do_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz1FriModel = VarModel(selParModel.getObject.lieferzeit1_Fr, selParModel.getObject.lieferzeit1_Fr_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz1SatModel = VarModel(selParModel.getObject.lieferzeit1_Sa, selParModel.getObject.lieferzeit1_Sa_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz1SunModel = VarModel(selParModel.getObject.lieferzeit1_So, selParModel.getObject.lieferzeit1_So_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	// for LT1 Txtfiedls 
	val lz2MonModel = VarModel(selParModel.getObject.lieferzeit2_Mo, selParModel.getObject.lieferzeit2_Mo_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz2TueModel = VarModel(selParModel.getObject.lieferzeit2_Di, selParModel.getObject.lieferzeit2_Di_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz2WedModel = VarModel(selParModel.getObject.lieferzeit2_Mi, selParModel.getObject.lieferzeit2_Mi_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz2ThuModel = VarModel(selParModel.getObject.lieferzeit2_Do, selParModel.getObject.lieferzeit2_Do_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz2FriModel = VarModel(selParModel.getObject.lieferzeit2_Fr, selParModel.getObject.lieferzeit2_Fr_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz2SatModel = VarModel(selParModel.getObject.lieferzeit2_Sa, selParModel.getObject.lieferzeit2_Sa_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
	val lz2SunModel = VarModel(selParModel.getObject.lieferzeit2_So, selParModel.getObject.lieferzeit2_So_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)

	// Creation of COMPONENTS
	val cbFdMon = MSAjaxCheckBox("fdMon", bestMoModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet))
	val cbFdTue = MSAjaxCheckBox("fdTue", bestDiModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet))
	val cbFdWed = MSAjaxCheckBox("fdWed", bestMiModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet))
	val cbFdThu = MSAjaxCheckBox("fdThu", bestDoModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet))
	val cbFdFri = MSAjaxCheckBox("fdFri", bestFrModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet))
	val cbFdSat = MSAjaxCheckBox("fdSat", bestSaModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getGPMSSet("fdSat")))
	val cbFdSun = MSAjaxCheckBox("fdSun", bestSoModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getGPMSSet("fdSun")))

	val tbLT1Mon = addOnChangeBehavior(MSRichGenTextField("1elt1", lz1MonModel, oDayWMC)(getMSSet(cbFdMon, lz1MonModel)))
	val tbLT1Tue = addOnChangeBehavior(MSRichGenTextField("1elt2", lz1TueModel, oDayWMC)(getMSSet(cbFdTue, lz1TueModel)))
	val tbLT1Wed = addOnChangeBehavior(MSRichGenTextField("1elt3", lz1WedModel, oDayWMC)(getMSSet(cbFdWed, lz1WedModel)))
	val tbLT1Thu = addOnChangeBehavior(MSRichGenTextField("1elt4", lz1ThuModel, oDayWMC)(getMSSet(cbFdThu, lz1ThuModel)))
	val tbLT1Fri = addOnChangeBehavior(MSRichGenTextField("1elt5", lz1FriModel, oDayWMC)(getMSSet(cbFdFri, lz1FriModel)))
	val tbLT1Sat = addOnChangeBehavior(MSRichGenTextField("1elt6", lz1SatModel, oDayWMC)(getMSSet(cbFdSat, lz1SatModel)))
	val tbLT1Sun = addOnChangeBehavior(MSRichGenTextField("1elt7", lz1SunModel, oDayWMC)(getMSSet(cbFdSun, lz1SunModel)))

	/**   * TAKE CARE - DO NOT make a new Line BEFORE second parameter list */
	//IM21361307 BBXD orders exported to MDLS incorrectly: When the user is selecting both check boxes for LT1 and LT2 then de-select the LT1 check box
	//the LT2 check box is getting disabled but not de-select and this is wrong, with this fix it will also de-select the value 
	val cbSdMon = MSAjaxCheckBox("sdMon", zweiteLiMoModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet4LT2CB(cbFdMon, zweiteLiMoModel)))
	val cbSdTue = MSAjaxCheckBox("sdTue", zweiteLiDiModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet4LT2CB(cbFdTue, zweiteLiDiModel)))
	val cbSdWed = MSAjaxCheckBox("sdWed", zweiteLiMiModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet4LT2CB(cbFdWed, zweiteLiMiModel)))
	val cbSdThu = MSAjaxCheckBox("sdThu", zweiteLiDoModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet4LT2CB(cbFdThu, zweiteLiDoModel)))
	val cbSdFri = MSAjaxCheckBox("sdFri", zweiteLiFrModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet4LT2CB(cbFdFri, zweiteLiFrModel)))
	val cbSdSat = MSAjaxCheckBox("sdSat", zweiteLiSaModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet4LT2CB(cbFdSat, zweiteLiSaModel)))
	val cbSdSun = MSAjaxCheckBox("sdSun", zweiteLiSoModel, ajaxFct, oDayWMC)(MSAjaxSettings(BlockingAjaxCallListener(), getMSSet4LT2CB(cbFdSun, zweiteLiSoModel)))

	val tbLT2Mon = addOnChangeBehavior(MSRichGenTextField("2elt1", lz2MonModel, oDayWMC)(getMSSet(cbSdMon, lz2MonModel)))
	val tbLT2Tue = addOnChangeBehavior(MSRichGenTextField("2elt2", lz2TueModel, oDayWMC)(getMSSet(cbSdTue, lz2TueModel)))
	val tbLT2Wed = addOnChangeBehavior(MSRichGenTextField("2elt3", lz2WedModel, oDayWMC)(getMSSet(cbSdWed, lz2WedModel)))
	val tbLT2Thu = addOnChangeBehavior(MSRichGenTextField("2elt4", lz2ThuModel, oDayWMC)(getMSSet(cbSdThu, lz2ThuModel)))
	val tbLT2Fri = addOnChangeBehavior(MSRichGenTextField("2elt5", lz2FriModel, oDayWMC)(getMSSet(cbSdFri, lz2FriModel)))
	val tbLT2Sat = addOnChangeBehavior(MSRichGenTextField("2elt6", lz2SatModel, oDayWMC)(getMSSet(cbSdSat, lz2SatModel)))
	val tbLT2Sun = addOnChangeBehavior(MSRichGenTextField("2elt7", lz2SunModel, oDayWMC)(getMSSet(cbSdSun, lz2SunModel)))

	val calValidFrom: MSRichDateTextField = new MSRichDateTextField("calendarOrderDay", VarModel(this.selDateofWeek, this.selDateofWeek_=)) {
		this.add(new AjaxFormComponentUpdatingBehavior("onchange") {
			override def onUpdate(target: AjaxRequestTarget) {
				odm = new TwoWeeks(selParModel.getObject, selDateofWeek, dtValidFrom(), dtValidTo(),mainScreen).orderDayMap
				target.add(oDayWMC)
				target.add(calendarWmc)
			}
			override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
			  super.updateAjaxAttributes(attributes)
			  attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
			}
		})
	}
	calValidFrom.setOutputMarkupId(true)
	calValidFrom.setVisible(true)
	calendarWmc.add(calValidFrom)

	/**
	 * Behavior to reaload via Ajax if the Textfield changes ...
	 */
	def addOnChangeBehavior[T](in: MSRichGenTextField[T]): MSRichGenTextField[T] = {
		in.add(new AjaxFormComponentUpdatingBehavior("onchange") {
			def onUpdate(target: AjaxRequestTarget) {
				odm = new TwoWeeks(selParModel.getObject, selDateofWeek, dtValidFrom(), dtValidTo(),mainScreen).orderDayMap
				//target.add(mainWmc);
				target.add(oDayWMC)
				target.add(calendarWmc)
			}
			override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
			  super.updateAjaxAttributes(attributes)
			  attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
			}
		})
		in
	} //end addBehavior

	var odm = new TwoWeeks(selParModel.getObject, selDateofWeek, dtValidFrom(), dtValidTo(),mainScreen).orderDayMap

	//  val monODE = odm(Monday)
	//  val tueODE = odm(Tuesday)
	//  val wedODE = odm(Wednesday)
	//  val thuODE = odm(Thursday)
	//  val friODE = odm(Friday)
	//  val satODE = odm(Saturday)
	//  val sunODE = odm(Sunday)
  val msgArtPrep = mainScreen.getKeyVal("NoAtriclesPrepared")
	val odFct = (od: OrderDayEntity) => { od.getAdjustedOrderDay }
	val isBlue = (od: OrderDayEntity) => { if (od.orderDayShift.size > 0) Option(" blue") else None }
  /*IM22121706 - Fix*/
  val isYellow = (od: OrderDayEntity) => { if (od.isEndOfOs) Option(" yellow") else if (od.orderDayShift.size > 0) Option(" blue") else None }
  
   /*IM22305924 -UFM - MCC DE - public holiday shifting not working as expected : new parameter added od: Option[OrderDayEntity] to handle in case OS split to show consecutive 
    * in tooltip text, even though the shifted days are not orderable days
    */
    val holTooltip = (od1: Option[OrderDayEntity],od2: Option[OrderDayEntity],od: Option[OrderDayEntity]) => { 
    var optStr:String=""
    if (od1 != None  && (od1.get.chkOPL == None || od.get.isEndOfOs) ) optStr = DateUtil.getDisplayDate(od1.get.orderDay, "dd.MM")
    if(od2 != None  && (od2.get.chkOPL == None|| od.get.isEndOfOs))   optStr = optStr + " " + DateUtil.getDisplayDate(od2.get.orderDay, "dd.MM")
    if(optStr.trim().equals(""))Option(msgArtPrep) else Option(optStr)
  }
  val ordList = List("ordMon","ordTue","ordWed","ordThu","ordFri","ordSat","ordSun")
	
	var tbOdMon = createLabel("ordMon", Monday, odFct, isYellow, calendarWmc, holTooltip)
	var tbOdTue = createLabel("ordTue", Tuesday, odFct, isYellow, calendarWmc, holTooltip)
	var tbOdWed = createLabel("ordWed", Wednesday, odFct, isYellow, calendarWmc, holTooltip)
	var tbOdThu = createLabel("ordThu", Thursday, odFct, isYellow, calendarWmc, holTooltip)
	var tbOdFri = createLabel("ordFri", Friday, odFct, isYellow, calendarWmc, holTooltip)
	var tbOdSat = createLabel("ordSat", Saturday, odFct, isYellow, calendarWmc, holTooltip)
	var tbOdSun = createLabel("ordSun", Sunday, odFct, isYellow, calendarWmc, holTooltip)

	val lt1Fct = (od: OrderDayEntity) => { od.getAdjusted1DelDay }
	val isRed1 = (od: OrderDayEntity) => { if (od.isRed1) Option(" red") else None }
	var tbFdMon = createLabel("1stDelMon", Monday, lt1Fct, isRed1, calendarWmc, holTooltip)
	var tbFdTue = createLabel("1stDelTue", Tuesday, lt1Fct, isRed1, calendarWmc, holTooltip)
	var tbFdWed = createLabel("1stDelWed", Wednesday, lt1Fct, isRed1, calendarWmc, holTooltip)
	var tbFdThu = createLabel("1stDelThu", Thursday, lt1Fct, isRed1, calendarWmc, holTooltip)
	var tbFdFri = createLabel("1stDelFri", Friday, lt1Fct, isRed1, calendarWmc, holTooltip)
	var tbFdSat = createLabel("1stDelSat", Saturday, lt1Fct, isRed1, calendarWmc, holTooltip)
	var tbFdSun = createLabel("1stDelSun", Sunday, lt1Fct, isRed1, calendarWmc, holTooltip)

	val lt2Fct = (od: OrderDayEntity) => { if (od.getAdjusted2LT < od.getAdjusted1LT) null else od.getAdjusted2DelDay }
	val isRed2 = (od: OrderDayEntity) => { if (od.isRed2) Option(" red") else None }
	var tbSdMon = createLabel("2ndDelMon", Monday, lt2Fct, isRed2, calendarWmc, holTooltip)
	var tbSdTue = createLabel("2ndDelTue", Tuesday, lt2Fct, isRed2, calendarWmc, holTooltip)
	var tbSdWed = createLabel("2ndDelWed", Wednesday, lt2Fct, isRed2, calendarWmc, holTooltip)
	var tbSdThu = createLabel("2ndDelThu", Thursday, lt2Fct, isRed2, calendarWmc, holTooltip)
	var tbSdFri = createLabel("2ndDelFri", Friday, lt2Fct, isRed2, calendarWmc, holTooltip)
	var tbSdSat = createLabel("2ndDelSat", Saturday, lt2Fct, isRed2, calendarWmc, holTooltip)
	var tbSdSun = createLabel("2ndDelSun", Sunday, lt2Fct, isRed2, calendarWmc, holTooltip)
	/**
	 * exceptionally use a builder method - do dertermine the model  and to add the html class to that label
	 */
	def createLabel(markupid: String, day: WeekDay, func: (OrderDayEntity) => Date,
		color: (OrderDayEntity) => Option[String], container: WebMarkupContainer, tooltip: (Option[OrderDayEntity],Option[OrderDayEntity],Option[OrderDayEntity]) => Option[String]): MSLabel[String] = {
		/*IM22121706 - Fix*/
    val blueRed = List(Option(" blue"), Option(" red"), Option(" yellow"))
		/*
		 *   x.chkOPL == None => Original ordday checked
		 *   x.chkOPL != None =>  mimic orderday (not really an orginal orderday)
		 * 
		 */
		
		val lbl: MSLabel[String] = MSLabel(markupid,
				VarModel(odm(day)._1.map(x => if( (x.isShiftDisp) || (blueRed.contains(color(x)) && x.chkOPL != None && x.orderDayShift.size >0) || (blueRed.contains(color(x)) && x.chkOPL == None) || (x.chkOPL == None)) DateUtil.getDisplayDate(func(x), "dd.MM") else "").getOrElse("     ")),
				container)

		val lblModel = VarModel(odm(day)._1.map(x => color(x)).getOrElse(None).getOrElse("xxx"))
		lbl.add(new AttributeAppender("class", lblModel))
			
	  if(ordList.contains(markupid)){
       val holidays = VarModel(tooltip(odm(day)._2.map(x =>x),  odm(day)._1.map(y => y), odm(day)._1.map(y => y) ).getOrElse(None))
       lbl.add(new AttributeAppender("osdata-tooltip",holidays))
		}		
		lbl
	}

	/* Utility methods in main screen */
	def getStoreMD = mainScreen.storeMD
	def getOSStoreGroup = mainScreen.osStoreGroups
	def getLoggedInUserID = mainScreen.getLoggedInUserID()
	def getOSMaintenanceGroupGlue = mainScreen.osmGroupGlue

	//  /**
	//   * To get the required store list, which will be shown in combo for adding a new store
	//   */
	////  def getCanAddedStLit = (getStoreMD.values.map(_.stNr).toList.diff(parentList.map(_.bkz.getOrElse(0)).toList)).map(ele => ele + "")
	//
	//  /* To get the already existing store list */
	//  def getExistingStores = parentList.map(_.bkz.getOrElse(0)).toList

	def getNewOSStoreEntity(): OSStoreEntity = {
		var st = OSStoreEntity(false, -1, None, None, "", None)
		st.bestelltag_Mo_=(false); st.bestelltag_Di_=(false); st.bestelltag_Mi_=(false); st.bestelltag_Do_=(false)
		st.bestelltag_Fr_=(false); st.bestelltag_Sa_=(false); st.bestelltag_So_=(false);
		st.zweitelief_Mo_=(false); st.zweitelief_Di_=(false); st.zweitelief_Mi_=(false); st.zweitelief_Do_=(false)
		st.zweitelief_Fr_=(false); st.zweitelief_Sa_=(false); st.zweitelief_So_=(false);

		st.lieferzeit1_Mo_=(None); st.lieferzeit1_Di_=(None); st.lieferzeit1_Mi_=(None); st.lieferzeit1_Do_=(None); st.lieferzeit1_Fr_=(None);
		st.lieferzeit1_Sa_=(None); st.lieferzeit1_So_=(None);
		st.lieferzeit2_Mo_=(None); st.lieferzeit2_Di_=(None); st.lieferzeit2_Mi_=(None); st.lieferzeit2_Do_=(None); st.lieferzeit2_Fr_=(None);
		st.lieferzeit2_Sa_=(None); st.lieferzeit2_So_=(None);

		st
	} //end of getNewOSStoreEntity

	//def isDisplayMode = launch_mode.equalsIgnoreCase(mainScreen.osMODE_DISPLAY)
	/*QC 20978*/
	var forDel1 = new AbstractDefaultAjaxBehavior {
		def respond(target: AjaxRequestTarget) {}

		override def renderHead(comp: Component, response: IHeaderResponse) {

			val str = """
	    
			  	$('tr > td#forDel1').hover(
					function(){
						$(this).attr('title' , '""" + mainScreen.getKeyVal("firstDelivery") + """');
					},
					function(){
						$(this).removeAttr('title');
					}
				);	  	
			  	
	    
			  	"""
//	  response.renderOnLoadJavaScript(str)
	  response.render(OnLoadHeaderItem.forScript(str))

		}
	}

	var lt1 = new AbstractDefaultAjaxBehavior {
		def respond(target: AjaxRequestTarget) {}

		override def renderHead(comp: Component, response: IHeaderResponse) {

			val str = """
	    
			  	$('tr > td#lt1').hover(
					function(){
						$(this).attr('title' , '""" + mainScreen.getKeyVal("exceptionLeadTime1") + """');
					},
					function(){
						$(this).removeAttr('title');
					}
				);	  	
			  	
	    
			  	"""
//	  response.renderOnLoadJavaScript(str)
	  response.render(OnLoadHeaderItem.forScript(str))

		}
	}

	var forDel2 = new AbstractDefaultAjaxBehavior {
		def respond(target: AjaxRequestTarget) {}

		override def renderHead(comp: Component, response: IHeaderResponse) {

			val str = """
	    
			  	$('tr > td#forDel2').hover(
					function(){
						$(this).attr('title' , '""" + mainScreen.getKeyVal("secondDelivery") + """');
					},
					function(){
						$(this).removeAttr('title');
					}
				);	  	
			  	
	    
			  	"""
//	  response.renderOnLoadJavaScript(str)
	  response.render(OnLoadHeaderItem.forScript(str))

		}
	}

	var lt2 = new AbstractDefaultAjaxBehavior {
		def respond(target: AjaxRequestTarget) {}

		override def renderHead(comp: Component, response: IHeaderResponse) {

			val str = """
	    
			  	$('tr > td#lt2').hover(
					function(){
						$(this).attr('title' , '""" + mainScreen.getKeyVal("exceptionLeadTime2") + """');
					},
					function(){
						$(this).removeAttr('title');
					}
				);	  	
			  	
	    
			  	"""
//	  response.renderOnLoadJavaScript(str)
	  response.render(OnLoadHeaderItem.forScript(str))

		}
	}

	var calendar = new AbstractDefaultAjaxBehavior {
		def respond(target: AjaxRequestTarget) {}

		override def renderHead(comp: Component, response: IHeaderResponse) {

			val str = """
	    
			  	$('tr > td#calendar').hover(
					function(){
						$(this).attr('title' , '""" + mainScreen.getKeyVal("calendarOrderDay") + """');
					},
					function(){
						$(this).removeAttr('title');
					}
				);	  	
			  	
	    
			  	"""
//	  response.renderOnLoadJavaScript(str)
	  response.render(OnLoadHeaderItem.forScript(str))	  

		}
	}

	var ordDay = new AbstractDefaultAjaxBehavior {
		def respond(target: AjaxRequestTarget) {}

		override def renderHead(comp: Component, response: IHeaderResponse) {

			val str = """
	    
			  	$('tr > td#ordDay').hover(
					function(){
						$(this).attr('title' , '""" + mainScreen.getKeyVal("orderDay") + """');
					},
					function(){
						$(this).removeAttr('title');
					}
				);	  	
			  	
	    
			  	"""
//	  response.renderOnLoadJavaScript(str)
	  response.render(OnLoadHeaderItem.forScript(str))	  

		}
	}

	var del1 = new AbstractDefaultAjaxBehavior {
		def respond(target: AjaxRequestTarget) {}

		override def renderHead(comp: Component, response: IHeaderResponse) {

			val str = """
	    
			  	$('tr > td#del1').hover(
					function(){
						$(this).attr('title' , '""" + mainScreen.getKeyVal("1stDeleveryDay") + """');
					},
					function(){
						$(this).removeAttr('title');
					}
				);	  	
			  	
	    
			  	"""
//	  response.renderOnLoadJavaScript(str)
	  response.render(OnLoadHeaderItem.forScript(str))	  

		}
	}

	var del2 = new AbstractDefaultAjaxBehavior {
		def respond(target: AjaxRequestTarget) {}

		override def renderHead(comp: Component, response: IHeaderResponse) {

			val str = """
	    
			  	$('tr > td#del2').hover(
					function(){
						$(this).attr('title' , '""" + mainScreen.getKeyVal("2ndDeleveryDay") + """');
					},
					function(){
						$(this).removeAttr('title');
					}
				);	  	
			  	
	    
			  	"""
//	  response.renderOnLoadJavaScript(str)
	  response.render(OnLoadHeaderItem.forScript(str))        
		}
	}

	this.add(forDel1)
	this.add(lt1)
	this.add(forDel2)
	this.add(lt2)
	this.add(calendar)
	this.add(ordDay)
	this.add(del1)
	this.add(del2)

} //end of OSCalendar

case class TwoWeeks(storeEnt: OSStoreEntity, oneDateInFirstWeek: Date, dtValidFrom: Date, dtValidTo: Date,mainScreen: OSDetailsScreen) {

	//  val bkz = storeEnt.bkz.map(_.toString).getOrElse("")
	//IM20664905 to compute holiday hier_lfd should be used not bkz
	val hier_lfd = storeEnt.hier_lfd.map(_.toString).getOrElse("")
	val steeringParam = (new SteeringParamTabGlue).loadSteeringParam
	val fourteenDaysList: List[WeekDay] = List(Monday, Tuesday, Wednesday, Thursday, Friday, Saturday, Sunday,
		NxMonday, NxTuesday, NxWednesday, NxThursday, NxFriday, NxSaturday, NxSunday)

	val (fourteenDays, dateDayMap, firstDay): (List[Date], Map[Date, WeekDay], Date) = prepareDates(oneDateInFirstWeek)
	
	var osGlue = new OSGlue()

	// deppending if a vl or a store is given, the result is either only a list of all global holidays OR the list of all specific holidays for that store
	//  lazy val holidays: List[Date] = //List ofDays
	//    if (bkz.length() == 0) (new HolidayUtil).loadHolidays(firstDay, DateUtil.getShiftedDay(firstDay, 14)).toList // only global holidays, Holger made glue
	//    else ((new HolidayUtil).loadHolidays(firstDay, DateUtil.getShiftedDay(firstDay, 14)).toList ++
	//      (new HolidayUtil).loadStoreHoliday(firstDay, DateUtil.getShiftedDay(firstDay, 14), bkz.toInt).toList) // holidays for store - so global and local ! Holger made glue
	//IM20664905
	val holidayUtil = new HolidayUtil()
	val lastDay = DateUtil.getShiftedDay(firstDay, 14)
	lazy val holidays: List[Date] = //List ofDays
		if (hier_lfd.length() == 0) holidayUtil.loadHolidays(firstDay, lastDay).toList // only global holidays, Holger made glue
		else holidayUtil.loadStoreHoliday(firstDay, lastDay, hier_lfd.toInt).toList // holidays for store - consider's global holidays also

	lazy val holidays99: List[Date] = {
    if(steeringParam.DispoDayHoliday99){
       List.empty[Date]
    }
    else{
		if (!hier_lfd.isEmpty()) {
			holidayUtil.loadHolidays99(firstDay, lastDay, Option(hier_lfd.toInt))
		} else {
			holidayUtil.loadHolidays99(firstDay, lastDay, None) 
		}
    }
	}

	def isSatOrderDay = steeringParam.satIsOrderDay
	def isSatDeliveryDay() = steeringParam.satIsDeliveryDay
	def isSunOrderDay = steeringParam.sunIsOrderDay
	def isSunDeliveryDay() = steeringParam.sunIsDeliveryDay
  def isSatOPLSet = steeringParam.satIsHolidayShift

	val saturdays: List[Date] = fourteenDays.filter(d => { DateUtil.getDayForDate(d) == Calendar.SATURDAY })
	val sundays: List[Date] = fourteenDays.filter(d => { DateUtil.getDayForDate(d) == Calendar.SUNDAY })

	def isFull(day: Date, map: Map[WeekDay, (Option[OrderDayEntity], Option[OrderDayEntity])]) = {
		/* !! as we are out of Bounds here, we do not check if the date isFull or Not.
          This place can only be reached if due to Shift for holiday/Sat/Sun the date goes earlier
          than what we are looking at */
		if (dateDayMap.contains(day)) {
			val dateDay = dateDayMap(day)
			if (map.contains(dateDay)) {
				val (r1, r2) = map(dateDay)
				if (r1 != None) (r2 != None) else false
			} else
				false
		} else {

			false
		}
	}

	/**
	 * calculates find out the days that causes a delay in delivery day
	 * method gets called recursively
	 * base day is the day tested in call, missing day is the no of LTdays which are needed
	 */
	def calcLT(baseDay: Date, missingDays: Int, impactDays: List[ImpactDay]): List[ImpactDay] = {
		if (missingDays == 0 && !(holidays.contains(baseDay) || (steeringParam.noDeliveryOnHoliday99 && holidays99.contains(baseDay)))
		    && !(!isSatDeliveryDay && saturdays.contains(baseDay)) 
		    && !(!isSunDeliveryDay && sundays.contains(baseDay))) impactDays
		else {
			val nextDay = DateUtil.getShiftedDay(baseDay, 1)
			if (holidays.contains(baseDay) || (steeringParam.noDeliveryOnHoliday99 && holidays99.contains(baseDay))) {
				calcLT(nextDay, missingDays, new Holiday(baseDay) :: impactDays)
			} else if (!isSatDeliveryDay && saturdays.contains(baseDay)) {
				log.debug("deliveryFreeSaturdays: " + saturdays.mkString(", "))
				calcLT(nextDay, missingDays, new SaturdayImpact(baseDay) :: impactDays)
			} else if (!isSunDeliveryDay && sundays.contains(baseDay)) {
				log.debug("deliveryFreeSundays: " + sundays.mkString(", "))
				calcLT(nextDay, missingDays, new SundayImpact(baseDay) :: impactDays)
			} else
				calcLT(nextDay, missingDays - 1, impactDays)
		}
	}

	def isChecked(date: Date): Boolean = {

		var day = date.getDay()

		day + 1 match {

			case Calendar.SUNDAY => if (storeEnt.bestelltag_So) return true else false
			case Calendar.MONDAY => if (storeEnt.bestelltag_Mo) return true else false
			case Calendar.TUESDAY => if (storeEnt.bestelltag_Di) return true else false
			case Calendar.WEDNESDAY => if (storeEnt.bestelltag_Mi) return true else false
			case Calendar.THURSDAY => if (storeEnt.bestelltag_Do) return true else false
			case Calendar.FRIDAY => if (storeEnt.bestelltag_Fr) return true else false
			case Calendar.SATURDAY => if (storeEnt.bestelltag_Sa) return true else false

		}

	}

	//  val nullO: OrderDayEntity = null

	/**
	 * the heart of the oderday calculation
	 * It generates a list of 14days, and requests Storeentity for each of these days recursively what is defined as lead time for it
	 * This does the mappping  between the Schema and concrete dates.
	 * Than for all found concrete orderdays than some tests are applied
	 * -hodiday first if orderday is a holiday, it can not be an orderday- so the orderday has to be moved to the day before.
	 * this is done by creation of a new Orderday(with a new date) and recall of the check Function with that new orderday
	 * -sunday as orderday -if so, ok, if not create a new oderday an call recursively
	 * -saturday as orderdayday- same as sun for
	 * -isfull (if there are already  two orderdays on a date, than a additional orderday cannot be added. It has to be moved to the day before.
	 *  this is the reason, why the dates are computed from end to front - because the delivery days that come later shall be handled first,
	 * and the youngers have to adjust
	 * than the lead times get be adjusted for holiday, and sat and sun as deliveryday
	 *
	 */
	lazy val orderDayMap: Map[WeekDay, (Option[OrderDayEntity], Option[OrderDayEntity])] = {
		val selectedOSDef=mainScreen.selGroup._lbDefs.filter(_._id.get.toString().equals(mainScreen.selGroup.selectedDefID.get.toString())).head
    def processDays(period: List[Date], resultMap: Map[WeekDay, (Option[OrderDayEntity], Option[OrderDayEntity])]): Map[WeekDay, (Option[OrderDayEntity], Option[OrderDayEntity])] = {
  	if (period.isEmpty) resultMap // base case
			else {
        var runDay = period.head
				var (found1LT, found2LT,found1LT4OPL) = storeEnt.getLeadTime(runDay)
        if(found1LT == None) {
          log.debug("runDay.getDay:" + runDay.getDay)
          log.debug("Before setting: found1LT:" + found1LT +"      found1LT4OPL:"+found1LT4OPL)
          found1LT=if(runDay.getDay != 0)  found1LT4OPL else None
          log.debug("After setting: found1LT:" + found1LT +"      found1LT4OPL:"+found1LT4OPL)
          storeEnt.foundLT14OPL_=(found1LT4OPL)
        }
				var newResultMap: Map[WeekDay, (Option[OrderDayEntity], Option[OrderDayEntity])] =
          if (found1LT != None) {
            var isOSUpperboudCheck = false
            val lowerDateBound = dtValidFrom //if (dtValidFrom.getTime.compareTo(firstDay.getTime()) < 0) dtValidFrom else firstDay
            
            /*IM22121706 - Fix*/
            /* In order to check holiday(s) beyond OS dtValidTo , maintained five different variables */
            var dtValidToPlus1 =  if(Option(dtValidTo) != None && Option(dtValidTo).get.before(lastDay)) DateUtil.getShiftedDay(dtValidTo, 1) else DateUtil.infiniteUtilDate
            var dtValidToPlus2 =  if(Option(dtValidTo) != None && Option(dtValidTo).get.before(lastDay)) DateUtil.getShiftedDay(dtValidTo, 2) else DateUtil.infiniteUtilDate
            var dtValidToPlus3 =  if(Option(dtValidTo) != None && Option(dtValidTo).get.before(lastDay)) DateUtil.getShiftedDay(dtValidTo, 3) else DateUtil.infiniteUtilDate
            var dtValidToPlus4 =  if(Option(dtValidTo) != None && Option(dtValidTo).get.before(lastDay)) DateUtil.getShiftedDay(dtValidTo, 4) else DateUtil.infiniteUtilDate 
            var dtValidToPlus5 =  if(Option(dtValidTo) != None && Option(dtValidTo).get.before(lastDay)) DateUtil.getShiftedDay(dtValidTo, 5) else DateUtil.infiniteUtilDate
            
            /*If new OS starts from Sunday  */
             if(sundays.contains(dtValidToPlus1)) {
                 dtValidToPlus1 = DateUtil.getShiftedDay(dtValidToPlus1, 1)
                 dtValidToPlus2 = DateUtil.getShiftedDay(dtValidToPlus1, 1)
                 dtValidToPlus3 = DateUtil.getShiftedDay(dtValidToPlus2, 1)
                 dtValidToPlus4 = DateUtil.getShiftedDay(dtValidToPlus3, 1)
                 dtValidToPlus5 = DateUtil.getShiftedDay(dtValidToPlus4, 1)
               } /* If new OS starts from Saturday  */
             else if (saturdays.contains(dtValidToPlus1) && ((holidays.contains(dtValidToPlus1) || holidays99.contains(dtValidToPlus1)) ) ){
               dtValidToPlus2 = DateUtil.getShiftedDay(dtValidToPlus1, 2)
               dtValidToPlus3 = DateUtil.getShiftedDay(dtValidToPlus2, 1)
               dtValidToPlus4 = DateUtil.getShiftedDay(dtValidToPlus3, 1)
               dtValidToPlus5 = DateUtil.getShiftedDay(dtValidToPlus4, 1)
             }/* If new OS starts from Friday  */
             else if (saturdays.contains(dtValidToPlus2) && ((holidays.contains(dtValidToPlus2) || holidays99.contains(dtValidToPlus2)) ) ){
               dtValidToPlus3 = DateUtil.getShiftedDay(dtValidToPlus2, 2)
               dtValidToPlus4 = DateUtil.getShiftedDay(dtValidToPlus3, 1)
               dtValidToPlus5 = DateUtil.getShiftedDay(dtValidToPlus4, 1)
             }/* If new OS starts from Thursday  */
             else if (saturdays.contains(dtValidToPlus3) && ((holidays.contains(dtValidToPlus3) || holidays99.contains(dtValidToPlus3)) ) ){
               dtValidToPlus4 = DateUtil.getShiftedDay(dtValidToPlus3, 2)
               dtValidToPlus5 = DateUtil.getShiftedDay(dtValidToPlus4, 1)
             }/* If new OS starts from Wedsday  */
             else if (saturdays.contains(dtValidToPlus4) && ((holidays.contains(dtValidToPlus4) || holidays99.contains(dtValidToPlus4)) ) ){
               dtValidToPlus5 = DateUtil.getShiftedDay(dtValidToPlus4, 2)
             }

            //val upperDateBound = Option(dtValidTo).getOrElse(DateUtil.infiniteUtilDate)   
            /* If any holiday(s) beyond OS dtValidTo check for 5 days with various combination of holiday & working day */
            val upperDateBound = if((    (holidays.contains(dtValidToPlus1) || holidays99.contains(dtValidToPlus1))
                                      && (holidays.contains(dtValidToPlus2) || holidays99.contains(dtValidToPlus2))
                                      && (holidays.contains(dtValidToPlus3) || holidays99.contains(dtValidToPlus3))
                                      && (holidays.contains(dtValidToPlus4) || holidays99.contains(dtValidToPlus4))
                                      && (holidays.contains(dtValidToPlus5) || holidays99.contains(dtValidToPlus5)) )
                                      
                                    || (    (holidays.contains(dtValidToPlus1) || holidays99.contains(dtValidToPlus1))
                                         && (holidays.contains(dtValidToPlus2) || holidays99.contains(dtValidToPlus2))
                                         && (holidays.contains(dtValidToPlus3) || holidays99.contains(dtValidToPlus3))
                                         && (holidays.contains(dtValidToPlus4) || holidays99.contains(dtValidToPlus4)) ) 
                                         
                                    || (    (holidays.contains(dtValidToPlus2) || holidays99.contains(dtValidToPlus2))
                                         && (holidays.contains(dtValidToPlus3) || holidays99.contains(dtValidToPlus3))
                                         && (holidays.contains(dtValidToPlus4) || holidays99.contains(dtValidToPlus4))
                                         && (holidays.contains(dtValidToPlus5) || holidays99.contains(dtValidToPlus5)) )
                                         
                                    || (    (holidays.contains(dtValidToPlus1) || holidays99.contains(dtValidToPlus1))
                                         && (holidays.contains(dtValidToPlus3) || holidays99.contains(dtValidToPlus3))
                                         && (holidays.contains(dtValidToPlus4) || holidays99.contains(dtValidToPlus4))
                                         && (holidays.contains(dtValidToPlus5) || holidays99.contains(dtValidToPlus5)) ) 
                                         
                                    || (    (holidays.contains(dtValidToPlus1) || holidays99.contains(dtValidToPlus1))
                                         && (holidays.contains(dtValidToPlus2) || holidays99.contains(dtValidToPlus2))
                                         && (holidays.contains(dtValidToPlus4) || holidays99.contains(dtValidToPlus4))
                                         && (holidays.contains(dtValidToPlus5) || holidays99.contains(dtValidToPlus5)) )                                          
                                         
                                    || (    (holidays.contains(dtValidToPlus1) || holidays99.contains(dtValidToPlus1))
                                         && (holidays.contains(dtValidToPlus2) || holidays99.contains(dtValidToPlus2))
                                         && (holidays.contains(dtValidToPlus3) || holidays99.contains(dtValidToPlus3)) ) 
                                         
                                    || (    (holidays.contains(dtValidToPlus2) || holidays99.contains(dtValidToPlus2))
                                         && (holidays.contains(dtValidToPlus3) || holidays99.contains(dtValidToPlus3))
                                         && (holidays.contains(dtValidToPlus4) || holidays99.contains(dtValidToPlus4)) )                                          
                                         
                                    || (    (holidays.contains(dtValidToPlus3) || holidays99.contains(dtValidToPlus3))
                                         && (holidays.contains(dtValidToPlus4) || holidays99.contains(dtValidToPlus4))
                                         && (holidays.contains(dtValidToPlus5) || holidays99.contains(dtValidToPlus5)) )   
                                         
                                    || (    (holidays.contains(dtValidToPlus2) || holidays99.contains(dtValidToPlus2))
                                         && (holidays.contains(dtValidToPlus4) || holidays99.contains(dtValidToPlus4))
                                         && (holidays.contains(dtValidToPlus5) || holidays99.contains(dtValidToPlus5)) ) 
                                         
                                    || (    (holidays.contains(dtValidToPlus4) || holidays99.contains(dtValidToPlus4))
                                         && (holidays.contains(dtValidToPlus5) || holidays99.contains(dtValidToPlus5)) )  
                                         
                                    || (    (holidays.contains(dtValidToPlus3) || holidays99.contains(dtValidToPlus3))
                                         && (holidays.contains(dtValidToPlus4) || holidays99.contains(dtValidToPlus4)) )
                                         
                                    || (    (holidays.contains(dtValidToPlus2) || holidays99.contains(dtValidToPlus2))
                                         && (holidays.contains(dtValidToPlus3) || holidays99.contains(dtValidToPlus3)) )   ) {
                                      isOSUpperboudCheck=true
                                      Option(dtValidToPlus5).getOrElse(DateUtil.infiniteUtilDate) 
                                    } else if((holidays.contains(dtValidToPlus1) || holidays99.contains(dtValidToPlus1))
                                            && (holidays.contains(dtValidToPlus2) || holidays99.contains(dtValidToPlus2))) {
                                      isOSUpperboudCheck=true
                                      Option(dtValidToPlus2).getOrElse(DateUtil.infiniteUtilDate) 

                                   } else if((holidays.contains(dtValidToPlus1) || holidays99.contains(dtValidToPlus1))) {
                                      isOSUpperboudCheck=true
                                      Option(dtValidToPlus1).getOrElse(DateUtil.infiniteUtilDate) 

                                   } else {
                                      Option(dtValidTo).getOrElse(DateUtil.infiniteUtilDate) 
                                   } 
            
						/* Now we have to add a orderday - the adjustment for order day and LT w.r.t. impact days has to be computed           */
						def check(od: OrderDayEntity): OrderDayEntity = {
							val date = DateUtil.getShiftedDay(od.orderDay, -od.orderDayShift.size)
							log.debug("date in Check: " + date)
              if (((holidays.contains(date) || holidays99.contains(date)) && !selectedOSDef.NoholidayShift)  && date.compareTo(upperDateBound) <= 0) { // && date.compareTo(upperDateBound) <= 0  log.debug("holidays list...:" + holidays)
                	log.debug("holidays list...:" + holidays)
                check(new OrderDayEntity(od.orderDay, od.orig1LT, od.orig2LT,
									new Holiday(date) :: od.orderDayShift, od.lt1Shift, od.lt2Shift))
							} else if (!isSunOrderDay && sundays.contains(date)){
                log.debug("isSunOrderDay...:" + isSunOrderDay + "  sundays list...:"+sundays)
								check(new OrderDayEntity(od.orderDay, od.orig1LT, od.orig2LT,
									new SundayImpact(date) :: od.orderDayShift, od.lt1Shift, od.lt2Shift))
              }	//else if (!isSatOrderDay && saturdays.contains(date))
                else if (!isSatOPLSet && saturdays.contains(date) && od.orderDayShift.size >0){
                  log.debug("isSatOPLSet...:" + isSatOPLSet + "  saturdays list...:"+saturdays)
								check(new OrderDayEntity(od.orderDay, od.orig1LT, od.orig2LT,
									new SaturdayImpact(date) :: od.orderDayShift, od.lt1Shift, od.lt2Shift))
                }	else if (isFull(date, resultMap)){
								check(new OrderDayEntity(od.orderDay, od.orig1LT, od.orig2LT,
									new OverloadImpact(date) :: od.orderDayShift, od.lt1Shift, od.lt2Shift))
//							else if (!isChecked(date))
//								check(new OrderDayEntity(od.orderDay, od.orig1LT, od.orig2LT,
//									new OverloadImpact(date) :: od.orderDayShift, od.lt1Shift, od.lt2Shift))
                } else {
								// Oderday check is done and was here successfull - we found a valid order day!
								// now the LT calculation
								
								
								//do not prepone order day for more than 2 days
								if(od.orderDayShift.size <= 6){ 
								
								var delDay1= osGlue.getDelDay1(storeEnt, od.getAdjustedOrderDay)
								
								od.setDeliveryDate1(delDay1)
								if(od.is2Delivery) {
								  var delDay2= osGlue.getDelDay2(storeEnt, od.getAdjustedOrderDay, delDay1)
								  od.setDeliveryDate2(delDay2)
								}
								od
								} else {
								  null
							}
						}
						}
            val od = check(new OrderDayEntity(period.head, found1LT, found2LT, List(), List(), List())) 
						if(od != null) {
              od.chkOPL_=(found1LT4OPL)
              if(od.orderDayShift.size >0) {od.isShiftDisp_=(true)}
              /*IM22121706 - Fix*/
              /* in order to set/notify the OS termination with color code 'Yesllow' if nay holiday behind the OS dtValidTo */
              if(isOSUpperboudCheck
                    && (Option(dtValidTo) != None 
                    && (dtValidToPlus1.compareTo(od.orderDay) == 0 
                        || dtValidToPlus2.compareTo(od.orderDay) == 0 
                        || dtValidToPlus3.compareTo(od.orderDay) == 0 
                        || dtValidToPlus4.compareTo(od.orderDay) == 0 
                        || dtValidToPlus5.compareTo(od.orderDay) == 0 )
                    )) od.isEndOfOS_=(isOSUpperboudCheck) 

						// as we now know the adjustedOrderDay, we have to add this to the map 
						// but ONLY if the day is in the week we want to see and in the bounds of Orderschema
						// which is given on dtValidFrom

						log.debug("bounds- lowerBound: " + lowerDateBound)
						log.debug("bounds- upperBound: " + upperDateBound)
						//          {
						//            val bound7Days = (DateUtil.getShiftedDay(firstDay, 7))
						//            if (bound7Days.getTime().compareTo(dtValidTo.getTime) <= 0) dtValidTo else bound7Days
						//          }
						/* if due to dateshift for Sun/Sat Or Holiday we reach a date before the period of Interest, we do not update resultMap*/
	
						if (od.getAdjustedOrderDay.getTime.compareTo(lowerDateBound.getTime()) < 0 ||
							od.getAdjustedOrderDay.getTime.compareTo(upperDateBound.getTime()) > 0 || !dateDayMap.contains(od.getAdjustedOrderDay)) {
							log.debug(" ...  did not update resultmap due to either out of bounds or  date not despectec")
							log.debug(" lower bound: " + lowerDateBound)
							log.debug(" upper bound: " + upperDateBound)
							log.debug(" datedayMap: Dates  " + dateDayMap.keySet.toList.sortWith(_.getTime() < _.getTime()))
							resultMap
						} else {
							val dateDday = dateDayMap(od.getAdjustedOrderDay)
							if (resultMap.contains(dateDday)) {
								val (r1, r2) = resultMap(dateDday)
								if (r1 == None) resultMap.updated(dateDday, (Option(od), None))
									else {
									  //for display purpose. make sure we have delivery 2 displayed
									  if(r1.get.getDeliveryDay2 == null){
                      					/** QC 38156
										if orderday preponed(MON => Holiday) to earlier day(FRI) then set the lt2 from the current od(FRI).
										*/
										
                      					r1.get.lt2ForOdShift=(od.orig2LT.getOrElse(0))
									    r1.get.setDeliveryDate2(od.getDeliveryDay2)
									  }
									  resultMap.updated(dateDday, (r1, Option(od)))
									}
							} else {
								resultMap.+(dateDday -> (Option(od), None))
							}
						}
						} else {
						  resultMap
						}
					} else { // no new Orderday ==> unchanged result map
						resultMap
					}
        /*IM22121706 - Fix*/
        /* OD is removed from the map beyond OS dtValidTo to avoid the display in UI*/
        if(Option(dtValidTo) != None && Option(dtValidTo).get.before(runDay)){
         newResultMap =  newResultMap-(dateDayMap(runDay)) 
        }
				processDays(period.tail, newResultMap)
			}
		}
		// fill up the list, so that in case no Orderday is on a day an set of None, None is returned

		val foundDays = processDays(fourteenDays, Map[WeekDay, (Option[OrderDayEntity], Option[OrderDayEntity])]())
    val allODList = for {
      day <- fourteenDaysList.take(7)
       
    } yield { selectedOSDef.NoholidayShift match {
      case true =>{
          if (foundDays.contains(day)){
             if((holidays.contains(foundDays(day)._1.get.getAdjustedOrderDay())) || (foundDays.contains(day) &&  holidays99.contains(foundDays(day)._1.get.getAdjustedOrderDay()))) (day -> (None, None))
           else (day -> foundDays(day))
          } else (day -> (None, None)) 
      }
  
      case false => if (foundDays.contains(day)) (day -> foundDays(day)) else (day -> (None, None)) 
    }}
		log.debug("-----------------------------------------------------------------")
		allODList.foreach(od => () => log.debug(od.toString))
		log.debug("-----------------------------------------------------------------")
		allODList.toMap
	}

	/* as a week will end on a Sunday and we will start to comupte the dates from 
  * the end (for easier check on overload restriction), we will provide that range of dates 
  */
	def prepareDates(oneDateInFirstWeek: Date): (List[Date], Map[Date, WeekDay], Date) = {
		//    val daysDiffToMonday = 6 - (Calendar.SATURDAY - DateUtil.getDayForDate(oneDateInFirstWeek))
		// the 2 is the difference between Saturday and Monday     
		val daysDiffToMonday = DateUtil.getDayForDate(oneDateInFirstWeek) - 2
		//    println("daydiff: " + daysDiffToMonday)
		val firstWeekDayDate = DateUtil.getShiftedDay(oneDateInFirstWeek, -daysDiffToMonday)

		val datesList = (for (factor <- (0 to 13).toList) yield { DateUtil.getShiftedDay(firstWeekDayDate, factor) }).reverse
		val date2Day = datesList.zip(fourteenDaysList.reverse).toMap
		//    log.debug("date2Day: " + date2Day)

		log.debug("(datesList ### date2Day ### firstWeekDayDate) " + datesList + "###" + date2Day + "###" + firstWeekDayDate)
		(datesList, date2Day, firstWeekDayDate)
	}
}

/**
 *   An Orderday is defined for a original date. This date might be adjusted due to "Impact days".
 * That means that if that date is either already full with orderdays with a higher original date ( limit
 *  is max two delivery days on one day)
 * OR
 * that day is a holiday,
 *
 * than that day has to be adjusted.
 * This class is NOT taking care of this rules especially for one reason: one single orderday can NOT decide if
 * that given order date is already used by other orderdays!
 */
case class OrderDayEntity(orderDay: Date, orig1LT: Option[Int], orig2LT: Option[Int] = None,
	orderDayShift: List[ImpactDay] = List(),
	lt1Shift: List[ImpactDay] = List(),
	lt2Shift: List[ImpactDay] = List() ) {

	def is1Delivery: Boolean = true
	def is2Delivery: Boolean = orig2LT.map(_ > 0).getOrElse(false)
	// adjustedOrderDay moves to earlier dates
	def getAdjustedOrderDay(): Date = DateUtil.getShiftedDay(orderDay, -orderDayShift.size)

	//  getAdjusted1DelDay moves to future
	//		  QC 19554: The orderDayShift.size is removed
	//  def getAdjusted1LT(): Int = orig1LT.get + orderDayShift.size + lt1Shift.size
	def getAdjusted1LT(): Int = Days.daysBetween(new DateTime(getAdjustedOrderDay), new DateTime(getDeliveryDay1)).getDays()//orig1LT.get + lt1Shift.size
	def getAdjusted1DelDay(): Date = getDeliveryDay1//DateUtil.getShiftedDay(getAdjustedOrderDay, getAdjusted1LT)
	//  getAdjusted2DelDay moves to future
	//QC 19554: The orderDayShift.size is removed
	//  def getAdjusted2LT: Int = orig2LT.map(_ + orderDayShift.size + lt2Shift.size).getOrElse(0)
	def getAdjusted2LT: Int = {
	  if(deliveryDay2 != null)
		  Days.daysBetween(new DateTime(getAdjustedOrderDay), new DateTime(getDeliveryDay2)).getDays()//orig2LT.map(_ + lt2Shift.size).getOrElse(0)
	  else 
	    0
	}
	//QC 18035 the result of night run and display are matching
	//in case of lt2 order day + leadtime2 is the starting point for calculation  
	//if del day 2 is less than or equal to del day 1 than add +1 to del day 1
	def getAdjusted2DelDay(): Date = getDeliveryDay2 /*{
		val original2DelDate = DateUtil.getShiftedDay(getAdjustedOrderDay, getAdjusted2LT)
		if (original2DelDate.compareTo(getAdjusted1DelDay()) <= 0) DateUtil.getShiftedDay(getAdjusted1DelDay(), 1) else original2DelDate
	}*/
  
	var lt2ForOdShift: Int = 0
 
  
	var deliveryDay1: Date = null
	var deliveryDay2: Date = null
	
	def getDeliveryDay1():Date = deliveryDay1
	
	def setDeliveryDate1(delDate1:Date)={
	  deliveryDay1 = delDate1
	}
	
	def getDeliveryDay2():Date = deliveryDay2
	def setDeliveryDate2(delDate2:Date)={
	  deliveryDay2 = delDate2
	}
	
	def isRed1():Boolean = {
	  //println("orig1LT: "+orig1LT.get)
	  //println("getAdjusted1LT: "+getAdjusted1LT)
	  getAdjusted1LT > orig1LT.get
	}
	
	def isRed2():Boolean = {
		if(lt2ForOdShift > 0)
       		getAdjusted2LT > lt2ForOdShift
    	else if(is2Delivery)
		   getAdjusted2LT > orig2LT.get 
	  	else
	    	false
	}
  
  var _chkOPL:Option[Int] = None
  def chkOPL  =  _chkOPL 
  def chkOPL_=(i: Option[Int]): Unit = {           
        _chkOPL = i 
   }
  
 
  var _isShiftDisp:Boolean = false
  def isShiftDisp = _isShiftDisp
  def isShiftDisp_=(b: Boolean):Unit={
    _isShiftDisp = b
  }
 
  var _isEndOfOS:Boolean = false
  def isEndOfOs = _isEndOfOS
  def isEndOfOS_=(b:Boolean):Unit={
    _isEndOfOS = b
  }
}

//############################  HELPER CASE  CLASSES  #################################################

case class Day() {}

class ImpactDay(impactDate: Date) extends Day {}
class Holiday(date: Date) extends ImpactDay(date) {}
class SaturdayImpact(date: Date) extends ImpactDay(date) {}
class SundayImpact(date: Date) extends ImpactDay(date) {}
class OverloadImpact(date: Date) extends ImpactDay(date) {}

abstract class WeekDay() {
	val dayNo: Int

	override def hashCode() = dayNo

	override def equals(other: Any): Boolean = {
		other match {
			case m: WeekDay => if (m.dayNo == this.dayNo) true else false
			case _: Throwable => false
		}
	}
}
//abstract class WeekDay() extends Day {}
@serializable
object Monday extends WeekDay() {
	val day = Calendar.MONDAY
	val dayNo = 1
}
@serializable
object Tuesday extends WeekDay() {
	val day = Calendar.TUESDAY
	val dayNo = 2
}
@serializable
object Wednesday extends WeekDay() {
	val day = Calendar.WEDNESDAY
	val dayNo = 3
}
@serializable
object Thursday extends WeekDay() {
	val day = Calendar.THURSDAY
	val dayNo = 4
}
@serializable
object Friday extends WeekDay() {
	val day = Calendar.FRIDAY
	val dayNo = 5
}
@serializable
object Saturday extends WeekDay() {
	val day = Calendar.SATURDAY
	val dayNo = 6
}
@serializable
object Sunday extends WeekDay() {
	val day = Calendar.SUNDAY
	val dayNo = 7
}
@serializable
object NxMonday extends WeekDay() {
	val day = Calendar.MONDAY
	val dayNo = 8
}
@serializable
object NxTuesday extends WeekDay() {
	val day = Calendar.TUESDAY
	val dayNo = 9
}
@serializable
object NxWednesday extends WeekDay() {
	val day = Calendar.WEDNESDAY
	val dayNo = 10
}
@serializable
object NxThursday extends WeekDay() {
	val day = Calendar.THURSDAY
	val dayNo = 11
}
@serializable
object NxFriday extends WeekDay() {
	val day = Calendar.FRIDAY
	val dayNo = 12
}
@serializable
object NxSaturday extends WeekDay() {
	val day = Calendar.SATURDAY
	val dayNo = 13
}
@serializable
object NxSunday extends WeekDay() {
	val day = Calendar.SUNDAY
	val dayNo = 14
}
