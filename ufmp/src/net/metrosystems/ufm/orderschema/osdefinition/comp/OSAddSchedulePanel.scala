package net.metrosystems.ufm.orderschema.osdefinition.comp

import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.seqAsJavaList
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.orderschema.entity.OSGlue
import net.metrosystems.ufm.orderschema.entity.OSStoreEntity
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsValidation
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener

@serializable
class OSAddSchedulePanel(val selParModel: VarModel[OSStoreEntity], id: String, parent: OSSchedulePanel,
  val launch_mode: String, window: MSModalWindow)
  extends Panel(id) {
  val osGlue = new OSGlue()
  var selStoreGroup: String = null
  val mainPage = parent.getMainPage
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat
  
  /* Initialize the store with existing store */
  var selStore: Option[Int] = selParModel.getObject.bkz
  var osGroupLi: List[String] = isAddMode match {
    case true => ((parent.getOSStoreGroup.map(_.groupName)).sortWith((e1, e2) => (e1 compareTo e2) < 0))
    case _ => List()
  }

  var storeLi: List[String] = isAddMode match {
    case true => parent.getCanAddedStLit.sortWith((a: String, b: String) => ((if (a != null && !a.equals("")) a.toInt else 0) < (if (b != null && !b.equals("")) b.toInt else 0)))
    case _ => if (selStore != None) List(selStore.get + "") else List()
  }

  val validation = new OSDetailsValidation(parent.mainScreen)
  val form = new Form("AddScheduleForm")
  this add (form)
  form.setOutputMarkupId(true)

  val headerWmc = new WebMarkupContainer("headerWmc")
  headerWmc.setOutputMarkupId(true)

  var cbStoreGroup = new DropDownChoice("StoreGroupList", VarModel(selStoreGroup, selStoreGroup_=), osGroupLi)
  cbStoreGroup.setOutputMarkupId(true)
  cbStoreGroup.setNullValid(true)
  cbStoreGroup.setEnabled(isAddMode)
  headerWmc.add(cbStoreGroup)

  var cbStore = new DropDownChoice("StoreList", VarModel(selStore, selStore_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None), storeLi)
  cbStore.setOutputMarkupId(true)
  cbStore.setNullValid(true)
  cbStore.setEnabled(isAddMode)
  headerWmc.add(cbStore)

  cbStoreGroup.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      selStore = None
      target.add(headerWmc)
    } //end of onUpdate
  })

  cbStore.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      selStoreGroup = null

      if (selStore != None) {
        var selMDStLi = parent.getStoreMD.values.toList.filter(_.stNr == selStore.get)
        if (selMDStLi.size > 0) {
          val selMDSt = selMDStLi(0)
          selParModel.getObject.bkz_=(Some(selMDSt.stNr)); selParModel.getObject.hier_lfd_=(Some(selMDSt.stHierLfd));
        }
      } else {
        selParModel.getObject.bkz_=(None); selParModel.getObject.hier_lfd_=(None);
      }
      //target.add(headerWmc)
      target.add(osCalendar)
    } //end of onUpdate
    
     override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
        super.updateAjaxAttributes(attributes);
        attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
      }
  })

  val txtLT1 = MSRichGenTextField("LeadTime1", VarModel(selParModel.getObject.LT1, selParModel.getObject.LT1_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None), classOf[String])
  txtLT1.add {
    new AjaxFormComponentUpdatingBehavior("onchange") {
      override def onUpdate(target: AjaxRequestTarget) {
        target.add(osCalendar)
      }
      
      override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
        super.updateAjaxAttributes(attributes);
        attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
      }
    }
  }

  val txtLT2 = MSRichGenTextField("LeadTime2", VarModel(selParModel.getObject.LT2, selParModel.getObject.LT2_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None), classOf[String])
  txtLT2.add {
    new AjaxFormComponentUpdatingBehavior("onchange") {
      override def onUpdate(target: AjaxRequestTarget) {
        // set flexibleLT2 to nothing ... 
        if (txtLT2.getModelObject() == "")
          unselectLT2
        target.add(osCalendar)
      }
      
      override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
        super.updateAjaxAttributes(attributes);
        attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
      }
    }
  }
  txtLT1.add(new PatternValidator("[0-9]+"))
  txtLT2.add(new PatternValidator("[0-9]+"))
  headerWmc.add(txtLT1)
  headerWmc.add(txtLT2)

  form.add(headerWmc)

  def unselectLT2 {
    resetLT2Value()
    val se = selParModel.getObject
    val bol = false
    se.zweitelief_Mo_=(bol)
    se.zweitelief_Di_=(bol)
    se.zweitelief_Mi_=(bol)
    se.zweitelief_Do_=(bol)
    se.zweitelief_Fr_=(bol)
    se.zweitelief_Sa_=(bol)
    se.zweitelief_So_=(bol)
  }

  def resetLT2Value() {
    val se = selParModel.getObject
    val newVal = None
    se.lieferzeit2_Mo_=(newVal)
    se.lieferzeit2_Di_=(newVal)
    se.lieferzeit2_Mi_=(newVal)
    se.lieferzeit2_Do_=(newVal)
    se.lieferzeit2_Fr_=(newVal)
    se.lieferzeit2_Sa_=(newVal)
    se.lieferzeit2_So_=(newVal)
  }
  //QC 18304
  val selValidFromDate = {
    val selOSDefValidFrom  = parent.selGroup.getSelectedDef().map(_.validFrom).getOrElse(new Date())
    val result = if(DateUtil.isFutureDate(selOSDefValidFrom)) selOSDefValidFrom else parent.selValidFrom
    result
  }

  val osCalendar = new OSCalendar("ScheduleComp", selParModel, parent.mainScreen, selValidFromDate,
    () => (parent.selGroup.getSelectedDef().map(_.validFrom).getOrElse(new Date())),
    () => (parent.selGroup.getSelectedDef().map(_.validTill).getOrElse(DateUtil.getShiftedDay(new Date(), 365))), launch_mode)
  osCalendar.setOutputMarkupId(true)
  form.add(osCalendar)

  /**
   * Open the model dialog to create a new schedule
   */
  var addSchedule = MSAjaxLink("Save", 
    (target: AjaxRequestTarget) => {
      launch_mode match {
        case parent.mainScreen.MODE_NEW => doAddNewSchedule(target)
        case parent.mainScreen.MODE_EDIT => doModifySchedule(target)
        case _ => log.debug("Requested launch_mode in OSAddSchedulePanel is not supported")
      }
    }, form)

  /**
   * To add a new Schedule
   */
  def doAddNewSchedule(target: AjaxRequestTarget): Unit = {
    /* To open a model dialog */
    try {
      log.debug("doAddNewSchedule")
      /* Get the model entity from the schedule panel */
      //      modelStEnty = osCalendar.modalStEnty

      val sbValidation = validation.isValidDefintion(selParModel.getObject, launch_mode, target)
      if (sbValidation.length() > 0) { mainPage.showInfoMsg(sbValidation.toString(), target) }
      else {
        log.debug("Selected Store Group:" + selStoreGroup)
        if (selStoreGroup != null && !(selStoreGroup.trim().equals(""))) {
          var selStoreGroupLi = parent.getOSStoreGroup.filter(_.groupName.equalsIgnoreCase(selStoreGroup))
          log.debug("Selected Store Group Li:" + selStoreGroupLi)
          if (selStoreGroupLi.size > 0) {
            var selStoreGroup = selStoreGroupLi.get(0)
            val selGroupStoreLi = parent.getOSMaintenanceGroupGlue.loadGrpStores(selStoreGroup.groupID.get).filter(_.isSelected)

            var lbOSStoreEnty = new ListBuffer[OSStoreEntity]()
            var lbExistSt = new ListBuffer[Int]()
            selGroupStoreLi.foreach(st => {
              /* if store is already defined in existing list, don't take it */
              if (!(parent.getExistingStores.contains(st.bkz.getOrElse(0)))) {
                /* Prepare the copies */
                /// REMOVE deepcopy !!!
                val modelCopy = UFMUtils.deepCopy(selParModel.getObject)
                modelCopy.resetChangeType; modelCopy.setChangeType(StateChangeType.ADD);
                modelCopy.bkz_=(st.bkz); modelCopy.hier_lfd_=(st.hier_lfd);
                lbOSStoreEnty.append(modelCopy)
              } else {
                lbExistSt.append(st.bkz.get)
              }
            })

            if (parent.doInsertSchedule(target, lbOSStoreEnty))
              window.close(target)

            /* Show message for already existing stores */
            if (lbExistSt.size > 0) {
              val params = HashMap[String, String]("stlist" -> lbExistSt.mkString(";"))
              mainPage.showInfoMsg(mainPage.getKeyValue("osStoresAlreadyExists", params), target)
            }
          } //end of size Check.
        } else if (selStore != None) {
          var selMDStLi = parent.getStoreMD.values.toList.filter(_.stNr == selStore.get)
          if (selMDStLi.size > 0) {
            val selMDSt = selMDStLi(0)
            selParModel.getObject.bkz_=(Some(selMDSt.stNr)); selParModel.getObject.hier_lfd_=(Some(selMDSt.stHierLfd));

            val lb = new ListBuffer[OSStoreEntity](); lb.append(selParModel.getObject);
            if (parent.doInsertSchedule(target, lb))
              window.close(target)
          } //end of size check.
        } else {
          /* Empty record is added with out selecting store and group */
          if (!validation.isVLRecordExists(parent.selGroup)) {
            selParModel.getObject.bkz_=(None); selParModel.getObject.hier_lfd_=(None);
            val lb = new ListBuffer[OSStoreEntity](); lb.append(selParModel.getObject);
            if (parent.doInsertSchedule(target, lb))
              window.close(target)
          } else {
            mainPage.showInfoMsg(mainPage.getKeyVal("osScheduleVLStAlreadyExists"), target)
          }
        } //end of selection check.

      } //end of validation check. 
    } catch {
      case e: Throwable => {
        mainPage.showErrorMsg(mainPage.getKeyVal("osgdScheduleInsertFailed") + ":" + e.getMessage(), target)
        log.error("" ,e)
      }
    } //end of try.
  } //end of add new schedule

  /**
   * To modify the existing Schedule
   */
  def doModifySchedule(target: AjaxRequestTarget): Unit = {
    log.debug("doModifySchedule")
    try {
      val logType = RootAppConstants.OS_SCHEDULE
      val level = RootAppConstants.DB_LEVEL_INF
      val sbValidation = validation.isValidDefintion(selParModel.getObject, launch_mode, target)
      if (sbValidation.length() > 0) { mainPage.showInfoMsg(sbValidation.toString(), target) }
      else {
        var osgDefEntityOption = parent.selGroup.getSelectedDef()
        if (osgDefEntityOption != None) {
          var osgDefEntyCopy = UFMUtils.deepCopy(osgDefEntityOption.get)
          osgDefEntyCopy.osStores.clear(); osgDefEntyCopy.osStores.append(selParModel.getObject)
          val oldSchedule = osgDefEntityOption.get.osStores.filter(_._schedId == selParModel.getObject._schedId).head
          val sbMsg = osGlue.doCreateNewOSDefForScheduleCUD(osgDefEntyCopy, parent.getLoggedInUserID, null, "U")
          if (sbMsg.length() == 0) {
            mainPage.showInfo("osgdScheduleUpdateSuccess", target)
          //after the update is done we log the old and new schedule in database log table            
          UFMUtils.log2db(logType, "OS ID: " + osgDefEntityOption.get._id.getOrElse("") + " SCH_BEFORE_UPD : " + oldSchedule.getScheduleInfo(), level, null)
          UFMUtils.log2db(logType, "OS ID: " + osgDefEntityOption.get._id.getOrElse("") + " SCH_AFTER_UPD  : " + selParModel.getObject.getScheduleInfo(), level, null)
            if (!DateUtil.isFutureDate(osgDefEntityOption.get.validFrom)) {
              //QC 19177 The validation messages are not shown after create/update/delete
              var lbDefs = parent.selGroup._lbDefs
              lbDefs.update(lbDefs.indexOf(osgDefEntityOption.get), osgDefEntyCopy)
              parent.selGroup.selectedDefID_=(osgDefEntyCopy._id)
              mainPage.headerPanel.modelEnty = mainPage.reloadData(osgDefEntyCopy, target)
              target.add(mainPage.headerPanel.wmc)
//              mainPage.pageParameters.set("paramDefValidFrom", RootApp.dateFormat.format(DateUtil.getNextDayDate()))
//              mainPage.pageParameters.set("isFromfilter", "true")
//              mainPage.pageParameters.set("paramDefId", osgDefEntyCopy._id.get)
//              setResponsePage(classOf[OSDetailsScreen], mainPage.pageParameters)
            }            
            //parent.doRefresh(target)
            if (parent.selGroup != null && parent.selGroup.getSelectedDef() != None) {
              parent.selGroup.getSelectedDef().get.reloadOsStores()
              parent.loadInitialData
            }

            /* Reset the changed object to the original object in the parent class */
            //val index = parent.parentList.update(parent.parentList.indexOf(parent.selectedParent), selParModel.getObject)

            /* Update the parent record */
            parent.osCalendar.odm
            target.add(parent.storeWmc)

            /* To reload the child records, which takes first record*/
            parent.reloadChildRecords()
            target.add(osCalendar.oDayWMC)
            target.add(parent.osCalendar)
            window.close(target)
          } else if(sbMsg.toString().contains("MDERR:")) {
            mainPage.showErrorMsg(mainPage.getKeyVal("OSArticlesMissingValidity") + ": "+sbMsg.toString().substring(6), target)
          } else {
            mainPage.showError("osExportFiled", target)
            mainPage.showErrorMsg(sbMsg.toString(), target)
          }

        } //end of selected def none check.
      } //end of validation.            
    } catch {
      case e: Throwable => {
        mainPage.showErrorMsg(mainPage.getKeyVal("osgdScheduleUpdateFailed") + ":" + e.getMessage(), target)
        log.error("" ,e)
      }
    } //end of try.
  } //end of doModifySchedule  

  /**
   * Open the model dialog to edit a schedule
   */
  var cancelDialog = MSAjaxLink("Cancel", 
    (target: AjaxRequestTarget) => {
      //      target.add(getPage())
      mainPage.removeMsg(target)
      window.close(target)
    },
    (target: AjaxRequestTarget) => {
      //      target.add(getPage())
      window.close(target)
    }, form)

  def isAddMode: Boolean = launch_mode match { case parent.mainScreen.MODE_NEW => true; case _ => false; }
  def isEditMode: Boolean = launch_mode match { case parent.mainScreen.MODE_EDIT => true; case _ => false; }
  def isDisplayMode: Boolean = launch_mode match { case parent.mainScreen.MODE_DISPLAY => true; case _ => false; }

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
}//end of OSSchedulePanel