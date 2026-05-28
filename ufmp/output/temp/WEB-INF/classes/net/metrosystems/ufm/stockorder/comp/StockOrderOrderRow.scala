package net.metrosystems.ufm.stockorder.comp

import scala.annotation.serializable
import scala.math.{ceil, round}
import scala.math.BigDecimal
import scala.math.BigDecimal.int2bigDecimal
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.IModel
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.behavior.{TableClickSelectionBehavior, TableHighlightBehavior}
import net.metrosystems.base.web.component.label.MSCurrencyLabel
import net.metrosystems.base.web.component.textfield.{MSRichCurrTextField, MSRichGenTextField}
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.ufm.stockorder.entity.StkOrdOrderEntity
import net.metrosystems.base.web.component.util.MSCompSettings
import java.util.Date
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import java.text.DecimalFormatSymbols
import org.apache.wicket.MarkupContainer
import org.apache.wicket.AttributeModifier
import org.apache.wicket.util.visit.IVisitor
import net.metrosystems.base.web.component.textfield.CurrencyPatternFieldValidator
import org.apache.wicket.markup.html.panel.FeedbackPanel
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.util.visit.IVisit
import net.metrosystems.ufm.common.util.UFMUtils
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.stockorder.entity.StkOrdSelectedFilterEntity  //UFM-949
import net.metrosystems.base.web.RootAppGlue
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.util.UFMUtils.{getGreenBoldAttModifier, getRedAttModifier ,getPinkBoldAttModifier}

class StockOrderOrderRow(id: String, vm: IModel[StkOrdOrderEntity],puarEntity: StkOrdSelectedFilterEntity, orderIdx: Int, delivDayIdx: Int, mainPage: StockOrderScreen) extends Panel(id) {
  
  //var for tabindex = index and globalindex allocation
  val separator = new DecimalFormatSymbols(RootApp.getDBLocale4Number).getDecimalSeparator()
  var stkOrdOrderEntity = vm.getObject()
  this setOutputMarkupId (true)
  val oldPrice = stkOrdOrderEntity._ufmPrice
  val dateFormat = DateUtil.dateFormat
  val initQty = stkOrdOrderEntity.ordQty
  val lc = RootApp.getDBLocale4Number
  val mPage = mainPage
  val locale = RootApp.getDBLocale4Number

  var visibleflag:Boolean=true
  //println(stkOrdOrderEntity.dcSupNo+":"+DateUtil.getDisplayDate(stkOrdOrderEntity.delDay))
  if(mainPage.MapOfvalues.get(stkOrdOrderEntity.dcSupNo+":"+DateUtil.getDisplayDate(stkOrdOrderEntity.delDay)).isDefined)visibleflag=mainPage.MapOfvalues.get(stkOrdOrderEntity.dcSupNo+":"+DateUtil.getDisplayDate(stkOrdOrderEntity.delDay)).get.toBoolean
  
  	/*
	 * US1420 && US1430
	 * 4 ,7 and 8 can read and write; 3 can only read 
	 */
  var max =0
 var sumcheck=0
 var Supplierpercentage=RootApp.MultiSupplierData(puarEntity.puar,puarEntity.projektID) 
 var dcLevelCheck=Supplierpercentage.groupBy{ element =>( element._1,element._2,element._3,element._4)}
 var dcLevelCheckSupplier=Supplierpercentage.groupBy{ element =>( element._1,element._2,element._3,element._4,element._5)}
 var oqMSCSettings = MSCompSettings(() => true, () => false)

  if (RootApp.sqsBoxCap(puarEntity.puar.toInt).equalsIgnoreCase("1") && (stkOrdOrderEntity.artEnty.cbb == 1) && (stkOrdOrderEntity.artEnty.isKg) && (stkOrdOrderEntity.suppEnty.isMultiple == true)){
    log.info("inside box " + stkOrdOrderEntity.ordQty )
    if(stkOrdOrderEntity.ordQty >0 && stkOrdOrderEntity.suppEnty.moq >0){
      log.info("inside box " + stkOrdOrderEntity.ordQty)
      stkOrdOrderEntity.ordQtytemp_=(stkOrdOrderEntity.ordQty/stkOrdOrderEntity.suppEnty.moq)
    }else stkOrdOrderEntity.ordQtytemp_=(stkOrdOrderEntity.ordQty)
    
    var vModelQty = VarModel(stkOrdOrderEntity.ordQtytemp, stkOrdOrderEntity.ordQtytemp_=)
    var ordQty = textBoxWithTab("ordQty", vModelQty , oqMSCSettings) 
    add(ordQty)
  }
  else{
    log.info("not inside box " + stkOrdOrderEntity.ordQty )
    var vModelQty = VarModel(stkOrdOrderEntity.ordQty, stkOrdOrderEntity.ordQty_=)
    var ordQty = textBoxWithTab("ordQty", vModelQty , oqMSCSettings) 
    add(ordQty)
  }
  
  var vModelPrice = VarModel(stkOrdOrderEntity.ufmPrice, stkOrdOrderEntity.ufmPrice_=)
  //QC_20020 - Stock Order : System must show the BUBP  if the Price is not defined (or) null
  var priceCompnent = currField("ufmPrice", vModelPrice ,oqMSCSettings)
  add(priceCompnent)
  
  var bubpmms = MSCurrencyLabel("bubpmms", VarModel(stkOrdOrderEntity.bubp)).setVisible(true)
  if(sumcheck!=0){   
           var keycheck=(stkOrdOrderEntity.artEnty.artNr,stkOrdOrderEntity.artEnty.varNr,stkOrdOrderEntity.artEnty.gebiNr,stkOrdOrderEntity.dcSupNo,stkOrdOrderEntity.suppNr)
           if(dcLevelCheckSupplier.contains(keycheck)){ 
             var percentagecheck=dcLevelCheckSupplier.get(keycheck).get
             if(max !=0 && percentagecheck.head._6 !=0 && (percentagecheck.head._6 == max)){
             bubpmms.add(getPinkBoldAttModifier())
           }
  }
  }
  add(bubpmms)
  //add(new MSCurrencyLabel("bubpmms", VarModel(stkOrdOrderEntity.bubp))).setVisible(true)
  
 
  
  add(new TableClickSelectionBehavior("#addOrderTbl"))
  add(new TableHighlightBehavior("#addOrderTbl"))
  
  def textBox[T](markupid: String, getter: => T, setter: T => Unit, cls: java.lang.Class[T]): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, VarModel(getter, setter), cls)
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    	def onUpdate(target: AjaxRequestTarget) {
    	}
    })
    textField
  } //end of textBox

  //Define Textbox with Tabindex
  def textBoxWithTab(markupid: String, model: IModel[Float], settings: MSCompSettings): MSRichFloatTextField = {
    //20120924:BSR:QC15788:Article Validity
    var fromDate: Option[Date] = None
    var toDate: Option[Date] = None
    /*13.2.000 : Fix for QC 21108: replaced the component MSRichGenTextField with
	     * MSRichFloatTextField */
    // val textField = MSRichGenTextField(markupid, model, cls){
    /* MultiSupplier Enabling and Disabling*/
       var sum=0
       
         //20120924:BSR:QC15788:Article Validity
      var blnEnabled = false
      
      stkOrdOrderEntity.artEnty.liValidityPeriod.foreach(ele => {
        fromDate = ele.from
        toDate = ele.to
        if (!blnEnabled)
          blnEnabled = if ((stkOrdOrderEntity.delDay.compareTo(DateUtil.getDate(dateFormat.format(fromDate.get))) >= 0
            && stkOrdOrderEntity.delDay.compareTo(DateUtil.getDate(dateFormat.format(toDate.get))) <= 0)&&visibleflag) true else false
        /*if dc sperr status is false  then disable the component */
        if (!stkOrdOrderEntity.dcSperrStatus) blnEnabled = false

      })
       
       var key=(stkOrdOrderEntity.artEnty.artNr,stkOrdOrderEntity.artEnty.varNr,stkOrdOrderEntity.artEnty.gebiNr,stkOrdOrderEntity.dcSupNo)
       if(dcLevelCheck.contains(key) && blnEnabled)
       {
           var getSupplier = dcLevelCheck.get(key).get
           for(i<-getSupplier){
              sum =sum + i._6
              if(i._6>max){
                max=i._6
              }
           }
           sumcheck=sum
          
           if(sum!=0){   
           var key1=(stkOrdOrderEntity.artEnty.artNr,stkOrdOrderEntity.artEnty.varNr,stkOrdOrderEntity.artEnty.gebiNr,stkOrdOrderEntity.dcSupNo,stkOrdOrderEntity.suppNr)
           if(dcLevelCheckSupplier.contains(key1)){ 
             var percentage=dcLevelCheckSupplier.get(key1).get
             if(percentage.head._6 == 0){
             blnEnabled =false 
             }
           }    
            if(!dcLevelCheckSupplier.contains(key1)){
               blnEnabled =false 
             } 
           }   
           
       }
       else if( blnEnabled && !dcLevelCheck.contains(key)) {
         blnEnabled = true 
       }
    
     
      
       if (mainPage.stkOrdUserRole == UserRole.FULLACCESS && fromDate != None && toDate != None) {
       oqMSCSettings= MSCompSettings(() => true, () => { blnEnabled })
      } else {
       oqMSCSettings= MSCompSettings(() => true, () => false)
      }
     val textField = MSRichFloatTextField(markupid, model, 2) (oqMSCSettings)
      
      
      
     // end of textField
  	
    textField.add(new AttributeModifier("tabindex", getTabIndexForQty() + ""))
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    	
      override def onError(target: AjaxRequestTarget, rte: RuntimeException) = {
        textField.setDefaultModelObject(stkOrdOrderEntity.ordQty.toString.replace('.', separator))
        target.add(textField)
      }
      
      def onUpdate(target: AjaxRequestTarget) {

        /*Enable the Save button*/
        mainPage.btnPanel.setSaveBtnStatus(true, target)
        /*QC20973:*/
        mainPage.btnPanel.setNotifyBtnStatus(true, target)
        mainPage.btnPanel.setOrderBtnStatus(true, target)

        /*
    	   * US1350
    	   * The user can order only multiples of the MOQ , if the "Multiple" check box is selected in the supplier panel
    	   * The user can order any quantity >= moq , if the "Multiple" check box is not selected
    	   */
        if (markupid.equals("ordQty")) {
             
          /*
//    	   *If price is negative  then assign the existing old value.  
//    	   */
          if (stkOrdOrderEntity.ordQty < 0) stkOrdOrderEntity.ordQty_=(initQty)
          /*
//    	  *If quantity is zero, then make the price also zero  
    	  */
          if (stkOrdOrderEntity.ordQty == 0) stkOrdOrderEntity.ufmPrice_=(0)
          /*QC20975*/
          //else  stkOrdOrderEntity.ufmPrice_= (stkOrdOrderEntity.bubp)//QC_20020 - Stock Order : System must show the BUBP  if the Price is not defined (or) null

          if (stkOrdOrderEntity.suppEnty != null) {

            val oldState = stkOrdOrderEntity.getChangeType
            if(RootApp.sqsBoxCap(puarEntity.puar.toInt).equalsIgnoreCase("1") && (stkOrdOrderEntity.artEnty.cbb == 1) && (stkOrdOrderEntity.artEnty.isKg)){
                if (stkOrdOrderEntity.suppEnty.isMultiple==true) {
                  val resultMoq = ceil(stkOrdOrderEntity.ordQtytemp).toFloat
                  stkOrdOrderEntity.ordQtytemp_=(resultMoq)
                  target.add(textField)
                  val result=getOneDicimal(resultMoq*stkOrdOrderEntity.suppEnty.moq)
                  stkOrdOrderEntity.ordQty = (result)
                  stkOrdOrderEntity.ordQty_=(result)
                  stkOrdOrderEntity.setChangeType(oldState)
                }
                else { 
                if ((stkOrdOrderEntity.ordQty <= stkOrdOrderEntity.suppEnty.moq) && stkOrdOrderEntity.ordQty > 0) {
                  stkOrdOrderEntity.ordQty = stkOrdOrderEntity.suppEnty.moq
                  stkOrdOrderEntity.ordQty_=(stkOrdOrderEntity.suppEnty.moq)
                  stkOrdOrderEntity.setChangeType(oldState)
                  textField.setDefaultModelObject(stkOrdOrderEntity.ordQty)  
                }
                if (stkOrdOrderEntity.ordQty > stkOrdOrderEntity.suppEnty.moq && stkOrdOrderEntity.ordQty > 0) {
                  stkOrdOrderEntity.ordQty = stkOrdOrderEntity.ordQty
                  stkOrdOrderEntity.ordQty_=(stkOrdOrderEntity.ordQty)
                  stkOrdOrderEntity.setChangeType(oldState)
                  textField.setDefaultModelObject(stkOrdOrderEntity.ordQty) 
                }

              }
            }
            else{
            if (stkOrdOrderEntity.suppEnty.isMultiple) {
              val result = getRounded2MOQ(stkOrdOrderEntity.ordQty, stkOrdOrderEntity.suppEnty.moq, stkOrdOrderEntity.suppEnty.isMultiple)
              stkOrdOrderEntity.ordQty = (result)
              stkOrdOrderEntity.ordQty_=(result)
              stkOrdOrderEntity.setChangeType(oldState)
              target.add(textField)

            } else {

              /* 12.2.200 : Fix for QC : 16574 - The user can set the order value back to zero , if he wants it */

              //QC_20020 - Stock Order : System must show the BUBP  if the Price is not defined (or) null	
              /*if ((stkOrdOrderEntity.ordQty <= stkOrdOrderEntity.suppEnty.moq) && stkOrdOrderEntity.ordQty > 0) {

                stkOrdOrderEntity.ordQty = stkOrdOrderEntity.suppEnty.moq
                stkOrdOrderEntity.ordQty_=(stkOrdOrderEntity.suppEnty.moq)
                stkOrdOrderEntity.setChangeType(oldState)
                target.add(textField)
              }*/
              if ((stkOrdOrderEntity.ordQty <= stkOrdOrderEntity.suppEnty.moq) && stkOrdOrderEntity.ordQty > 0) {
                  stkOrdOrderEntity.ordQty = stkOrdOrderEntity.suppEnty.moq
                  stkOrdOrderEntity.ordQty_=(stkOrdOrderEntity.suppEnty.moq)
                  stkOrdOrderEntity.setChangeType(oldState)
                  textField.setDefaultModelObject(stkOrdOrderEntity.ordQty)  
                }
                if (stkOrdOrderEntity.ordQty > stkOrdOrderEntity.suppEnty.moq && stkOrdOrderEntity.ordQty > 0) {
                  stkOrdOrderEntity.ordQty = stkOrdOrderEntity.ordQty
                  stkOrdOrderEntity.ordQty_=(stkOrdOrderEntity.ordQty)
                  stkOrdOrderEntity.setChangeType(oldState)
                  textField.setDefaultModelObject(stkOrdOrderEntity.ordQty) 
                }

            }
            }
//
          } //  end of checking suppEnty  

          /*QC 20545: message shown if the article validity ends on the delivery day*/
          if (stkOrdOrderEntity.delDay.compareTo(DateUtil.getDate(dateFormat.format(toDate.get))) == 0 && stkOrdOrderEntity.ordQty > 0) {
            target.appendJavaScript("alert('" + mPage.getKeyVal("checkArtValidity") + "');");
          }
          //QC_20020 - Stock Order : System must show the BUBP  if the Price is not defined (or) null
          target.add(priceCompnent)
        } // end of ordQty markuid check

        /*Validation QC14956*/
        if (vm.getObject().artEnty.isKg == false) {

          if (locale.getCountry().equalsIgnoreCase("US")) {
            if (textField.getValue().contains(".")) {
              if (target != null) {
                stkOrdOrderEntity.ordQty_=(ceil(stkOrdOrderEntity.ordQty).toFloat)
                target.add(textField)
              }
            }
          } else {
            if (textField.getValue().contains(",")) {
              if (target != null) {
                stkOrdOrderEntity.ordQty_=(ceil(stkOrdOrderEntity.ordQty).toFloat)
                target.add(textField)
              }
            }
          }
        } else {
          if (!stkOrdOrderEntity.suppEnty.isMultiple) {
            if (locale.getCountry().equalsIgnoreCase("US")) {
              if (textField.getValue().contains(".")) {
                if (target != null) {
                  stkOrdOrderEntity.ordQty_=(ceil(stkOrdOrderEntity.ordQty).toFloat)
                  target.add(textField)
                }
              }
            } else {
              if (textField.getValue().contains(",")) {
                if (target != null) {
                  stkOrdOrderEntity.ordQty_=(ceil(stkOrdOrderEntity.ordQty).toFloat)
                  target.add(textField)
                }
              }
            }
          }
        }

    	}

    })
    
   /* if (RootApp.sqsBoxCap(puarEntity.puar.toInt).equalsIgnoreCase("1") && (stkOrdOrderEntity.artEnty.cbb == 1) && (stkOrdOrderEntity.artEnty.isKg) && (stkOrdOrderEntity.suppEnty.isMultiple == true)){
    if (markupid.equals("ordQty")) {
            val qty1=stkOrdOrderEntity.ordQty
            val result=if(stkOrdOrderEntity.suppEnty.moq>0){getOneDicimal(qty1/stkOrdOrderEntity.suppEnty.moq).toString()} else qty1 
            textField.setDefaultModelObject(result)
          }
    }
    */
 
   //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js)))  
    
    textField
  } //end of textBox

  // this method creates an ajax enabled currency field.  
  def currField(markupid: String, model: IModel[BigDecimal],settings: MSCompSettings): MSRichCurrTextField = {
    val textField = MSRichCurrTextField(markupid, model) (oqMSCSettings)
      //20120924:BSR:QC15788:Article Validity
      var fromDate: Option[Date] = None
      var toDate: Option[Date] = None
      var blnEnabled = false
      stkOrdOrderEntity.artEnty.liValidityPeriod.foreach(ele => {
        fromDate = ele.from
        toDate = ele.to
        if (!blnEnabled) blnEnabled = if ((stkOrdOrderEntity.delDay.compareTo(DateUtil.getDate(dateFormat.format(fromDate.get))) >= 0
          && stkOrdOrderEntity.delDay.compareTo(DateUtil.getDate(dateFormat.format(toDate.get))) <= 0)&&visibleflag) true
        else false
        /*if dc sperr status is true then disable the component */
        if (!stkOrdOrderEntity.dcSperrStatus) blnEnabled = false
      })

      if (mainPage.stkOrdUserRole == UserRole.FULLACCESS && fromDate != None && toDate != None) {
        MSCompSettings(() => true, () => { blnEnabled })
      } else {
        MSCompSettings(() => true, () => false)
      }
    
    
    
    textField.add(new AttributeModifier("tabindex", getTabIndexForPrice() + ""))
    textField.add(new CurrencyPatternFieldValidator())
        textField.add(new AjaxEventBehavior("onBlur") {
          def onEvent(target: AjaxRequestTarget) {
            target.getPage().visitChildren(classOf[FeedbackPanel], new IVisitor[FeedbackPanel, Void]() {
              override def component(component: FeedbackPanel, visit: IVisit[Void]) {
                if (component.isVisibleInHierarchy() && component.anyMessage()) {
                  target.appendJavaScript("$('input[tabindex=" + (getTabIndexForPrice()) + "]').select()")
                  target.add(component);
                }
              }
            })

          }
        })
    
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      override def onError(target: AjaxRequestTarget, rte: RuntimeException) = {
        textField.setDefaultModelObject(oldPrice.toString.replace('.', separator))
        target.add(textField)
      }
      def onUpdate(target: AjaxRequestTarget) {
        mainPage.removeMsg(target)
        if (RootApp.priceDevPercBuyers.toFloat > 0) {
              var devPer = UFMUtils.getDeviationPercentage(stkOrdOrderEntity.bubp.toFloat, stkOrdOrderEntity.ufmPrice.toFloat)
              if (devPer > RootApp.priceDevPercBuyers.toFloat) target.appendJavaScript("if(!confirm( ' "+mainPage.getKeyValue("price_deviation", HashMap("precentage" -> RootApp.priceDevPercBuyers ))+"'  )){return $('input[tabindex=" + (getTabIndexForPrice) + "]').select();}")
            }

        /*Enable the Save button*/
        mainPage.btnPanel.setSaveBtnStatus(true, target)

        /*
	   * US1330:
	   * The price update is possible only upto the time decided in the general parameter. After that no price update is allowed for the order
	   */

        if (markupid.equals("ufmPrice")) {

          /*
    	   *If price is negative  then assign the existing old value.  
    	   */
          if (stkOrdOrderEntity.ufmPrice < 0) stkOrdOrderEntity.ufmPrice_=(oldPrice)

          /*
    	  *If quantity is zero, then make the price also zero  
    	  */
          if (stkOrdOrderEntity.ordQty == 0) stkOrdOrderEntity.ufmPrice_=(0)

        }
        target.add(textField);

      }
    })
    
    //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js)))    
    
    textField
  }  // end of  currField  
    
    
    
  /*
   * This method is used to get possible value w.r.t MOQ and factor  
   */
    
  def getRounded2MOQ(dist: Float, moq: Float, moqFlag: Boolean) = {
    var tDist = dist
    if(moqFlag) {
      val rem = getOneDicimal(dist % moq)
      if(rem != 0) tDist = tDist - rem + moq
    } else {
      val rem = getOneDicimal(dist % 1f)
      if(rem != 0) tDist = tDist - rem + 1f          
    }
    tDist
  }
  
  def getOneDicimal(value: Float) = {
    round(value*10000).toFloat / 10000
  }        

  
  	def getTabIndexForQty() :Int = {
  		//is *2 because there are two fields(quantity and price for each day)
  		mainPage.tabIndexStartValue + orderIdx * mainPage.totalDelDaysDc * 2 + delivDayIdx
  	}
  
  	def getTabIndexForPrice() :Int = {
  		getTabIndexForQty() + 1
  	}
  	
}//end of StockOrderOrderRow