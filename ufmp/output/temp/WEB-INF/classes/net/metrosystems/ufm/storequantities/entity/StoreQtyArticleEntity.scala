package net.metrosystems.ufm.storequantities.entity

import java.util.Date
import scala.annotation.serializable
import scala.runtime.RichInt
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.{StateChange, StateChangeType}
import net.metrosystems.ufm.common.util.OrderDays
import net.metrosystems.ufm.common.util.LeadTimes
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.util.ArticlePromotionEntity
import scala.collection.mutable.ListBuffer
import java.lang.{Boolean => JBoolean}
import net.metrosystems.base.web.RootAppConstants

@serializable
case class StoreQtyArticleEntity( 
                  var artNr:    Int,
                                  var varNr:    Int,
                                  var gebiNr:   Int,
                                  var sortGrpNr:    Int,
                                  var subSysNr: Int,
                                  var artDesc:  String,
                                  var varDesc:  String,
                                  var dcNr: Int,
                                  var projetId:Long,
                                  var projetArticleId:Long,
                                  var salesBdl:   Int =0,  //csb content sales bundle 
                                  var buyingBdl:  Int  =0,   // cbb content buying bundle
                                  var buyingBdlQty: Float =0f,
                                  var dcName:String="",
                                  var dcmoq:    Float=0f,
                                  var dcFactor:Boolean =false,
                        var slHierLfd:     Int = 0,
                        var salesLineNr:     Int = 0,   
                        var isSplitAllowed: Boolean = false,   //zb_rt_bkz2_view.kz_liefersplit = 1 indicates split is allowed
                        var isPromotionActive:Boolean = false, //
                                  var splitEnty1: SplitEntity1 = SplitEntity1(0f,0f,0f,0f),
                                  var splitEnty2: SplitEntity2 = SplitEntity2(0f,0f,0f,0f)
                                  //var promotionEntities: ArrayBuffer[PromotionEntity] =  ArrayBuffer[PromotionEntity] ()   will be handled if requires 
                                  
    
) extends Persistable[StoreQtyArticleEntity] 
  with OrderDays
  with LeadTimes
  with StateChange{
  
  def avg = new ArtVarGeb(artNr, varNr, gebiNr)
  
   var blockArt:Boolean =true
   var isBlockArtChanged = false
   var isFromNightRunNot=false
        
  val tablename = ""

  private  var _margin         = 0F  //ma_nww_hier_kalk_dat   spanne

  private  var _ekBuyPriceToday = 0F  // ma_nww_hier_kalk_dat reke_eur
  
  private  var _vkSellPriceToday    = 0F  // MA_NWW_HIER_VAR_VK_GEBI_DAT    nww_vk_preis
  private  var _vkSellPriceDD1    = 0F  // MA_NWW_HIER_VAR_VK_GEBI_DAT    nww_vk_preis
  private  var _vkSellPriceDD2    = 0F  // MA_NWW_HIER_VAR_VK_GEBI_DAT    nww_vk_preis
  
  private  var _todayQty       = 0F
  private  var _futureQty      = 0F
  private  var _comments:Option[String]       = None   
  private  var _ordStatus1       = "" 
  private  var _ordStatus2       = ""
    
  private  var _taxClass       = ""    //MA_ERG_DAT.u03_hkl  ( trading code) 
  private  var _hklBez         = ""    // rt_hkl.hkl_bez
    
  private  var _va             = ""    // MA_GEBI_LOG_DAT.UC4_VERP_ART  (pacakging type  box ,net ,carten etc ) 
  private  var _merchGrp       = ""   // from in memoryh data
  
  private  var _klbm           = 0f    // dcmoq * buyingBdlQty
  
  private var _sqsBoxes        =0f
  
  private var _sqsDMS           =0f
  
  private  var kgPiece : Int      = 0 
  private  var bcCode : Int      = 0 
  private  var procCode : Int      = 0 
  private  var _cfaNumber : Int      =_ 
  
  private var _sqsSB           =0f
  private var _asstCode :String       =""
 
  private  var _del1Split      = 0
  private  var _del2Split      = 0
  
  
  private  var _bestZeit      = 0   ///zb_t_markt_best_temp_xd.best_ende_zeit
   private  var _ordQty1      = 0f
  private  var _ordQty2      = 0f
  
  private  var _ordQty1temp      = 0f
  private  var _ordQty2temp    = 0f
  
  private  var _delDay1:Date      = _
  private  var _delDay2:Date      = _
  var _multiordQty2      = 0f
  var _multiordQty3     = 0f
  var _multiordQty4     = 0f
   
   
  var _multiordQty22      = 0f
  var _multiordQty23     = 0f
  var _multiordQty24     = 0f
   
   /*var storespliteDelDates =(true,false,true,false)
  var storeMultiSplit =false
  storeMultiSplit = (storespliteDelDates._2==true || storespliteDelDates._3==true || storespliteDelDates._4==true)*/
 
  
  
  private  var _maxSplitAtArtLevel      = 0
  private  var _expiryDays = ""
  private  var _isSlowMovingArticle = false
  private  var _openDelQtyCurrMonth           = 0f   
  private  var _openDelQtyNextMonth           = 0f  
  private  var _storeStock                    = 0f
  private  var _storeSales                    = 0f
  private  var _storeOpenStock                = 0f 
  //dms from MOVIE
  private  var _dms                           = 0f 
  private var _promoType: String = ""
  var flowType:String=""

  var cot1:String = ""
  var cot2:String = ""
  var isRelease1Done = false
  var isRelease2Done = false
  var isCot1Over = false
  var isCot2Over = false
  var isQty1Modified = false
  var isQty2Modified = false
  var isMMSStoreImport = false 
  var tourList = ListBuffer[Boolean]()

  var commSupp:String=""
  
  
  def multiordQty2:Float= _multiordQty2
  
   def multiordQty2_=(value:Float):Unit={
    if(value >0f && (ordStatus1.equals("")||(ordStatus1=="IWO"))){ 
      setChangeType(StateChangeType.ADD)
    }
    _multiordQty2=value
  }
  def multiordQty3:Float= _multiordQty3
  
   def multiordQty3_=(value:Float):Unit={
    if(value >0f && (ordStatus1.equals("")||(ordStatus1=="IWO"))){ 
      setChangeType(StateChangeType.ADD)
    }
    _multiordQty3=value
  }
  def multiordQty4:Float= _multiordQty4
  
   def multiordQty4_=(value:Float):Unit={
    if(value >0f && (ordStatus1.equals("")||(ordStatus1=="IWO"))){ 
      setChangeType(StateChangeType.ADD)
    }
    _multiordQty4=value
  }
  
 
  def multiordQty22:Float= _multiordQty22
  
   def multiordQty22_=(value:Float):Unit={
    if(value >0f && (ordStatus2.equals("")||(ordStatus2=="IWO"))){ 
      setChangeType(StateChangeType.ADD)
    }
    _multiordQty22=value
  }
  def multiordQty23:Float= _multiordQty23
  
   def multiordQty23_=(value:Float):Unit={
    if(value >0f && (ordStatus1.equals("")||(ordStatus1=="IWO"))){ 
      setChangeType(StateChangeType.ADD)
    }
    _multiordQty23=value
  }
  def multiordQty24:Float= _multiordQty24
  
   def multiordQty24_=(value:Float):Unit={
    if(value >0f && (ordStatus1.equals("")||(ordStatus1=="IWO"))){ 
      setChangeType(StateChangeType.ADD)
    }
    _multiordQty24=value
  }
  
  var _ordNo1:Long=_
  var _ordNo2:Long=_
   private var  _parentId1  = 0L
  private var  _parentId2  = 0L

  var _skuBdl:  Int  =_   // Supply Keeping Unit bundle
  
  
  var _tabIndex: Int = 0
  def tabIndex = _tabIndex
  def tabIndex_=(i: Int): Unit = {
    _tabIndex = i
  }
   var _tabIndex2: Int = 0
  def tabIndex2 = _tabIndex2
  def tabIndex2_=(i: Int): Unit = {
    _tabIndex2 = i
  }
  var _LT1: Option[Int] = None
  def LT1 = _LT1
  def LT1_=(i: Option[Int]): Unit = {
    _LT1 = i
  }

  var _LT2: Option[Int] = None
  def LT2 = _LT2
  def LT2_=(i: Option[Int]): Unit = {
    _LT2 = i
  } 
    /** To get/set the required orderNo1  */
   def ordNo1=_ordNo1
   def ordNo1_=(value:Long):Unit={
    _ordNo1=value
  }
    /** To get/set the required orderNo2  */
   def ordNo2=_ordNo2
   def ordNo2_=(value:Long):Unit={
    _ordNo2=value
  }
  
   
    /** To get/set the required skuBdl  */
   def skuBdl=_skuBdl
   def skuBdl_=(value:Int):Unit={
    _skuBdl=value
  }
  
     /** To get/set the required delDay1  */
  def delDay1 = _delDay1
  def delDay1_=(value:Date): Unit = {   
    _delDay1 = value
  }                                     
 
        /** To get/set the required delDay2  */
  def delDay2 = _delDay2
  def delDay2_=(value:Date): Unit = {   
    _delDay2 = value
  } 

   /** To get/set the required openDelDate  */
  def openDelQtyNextMonth = _openDelQtyNextMonth
  def openDelQtyNextMonth_=(value:Float): Unit = {    
    _openDelQtyNextMonth = value
  } 
  
  
     /** To get/set the required ordQty1  */
  def ordQty1 = _ordQty1
  def ordQty1_=(value: Float): Unit = {
     if(value >0f && (ordStatus1.equals("")||(ordStatus1=="IWO"))){ 
      setChangeType(StateChangeType.ADD)
/*    }else if(ordStatus1.equals("NEW")){ 
      setChangeType(StateChangeType.UPDATE)*/
    }
    _ordQty1 = value
  }                                     
                                  

       /** To get/set the required ordQty2  */
  def ordQty2= _ordQty2
  def ordQty2_=(value: Float): Unit = { 
     if(value >0f && (ordStatus2.equals("")||(ordStatus2=="IWO"))){ 
      setChangeType(StateChangeType.ADD)
/*    }else if(ordStatus2.equals("NEW")){ 
      setChangeType(StateChangeType.UPDATE)*/
    }
    _ordQty2 = value
  } 
  
  /** To get/set the required ordQty1  */
  def ordQty1temp = _ordQty1temp
  def ordQty1temp_=(value: Float): Unit = {
     if(value >0f && (ordStatus1.equals("")||(ordStatus1=="IWO"))){ 
      setChangeType(StateChangeType.ADD)
/*    }else if(ordStatus1.equals("NEW")){ 
      setChangeType(StateChangeType.UPDATE)*/
    }
    _ordQty1temp = value
  }    
  
   /** To get/set the required ordQty2  */
  def ordQty2temp= _ordQty2temp
  def ordQty2temp_=(value: Float): Unit = { 
     if(value >0f && (ordStatus2.equals("")||(ordStatus2=="IWO"))){ 
      setChangeType(StateChangeType.ADD)
/*    }else if(ordStatus2.equals("NEW")){ 
      setChangeType(StateChangeType.UPDATE)*/
    }
    _ordQty2temp = value
  } 
  
       /** To get/set the required del1Split  */
  def del1Split = _del1Split
  def del1Split_=(value: Int): Unit = {   
    _del1Split = value
  }   
  
       /** To get/set the required del2Split  */
  def del2Split = _del2Split
  def del2Split_=(value: Int): Unit = {   
    _del2Split = value
  }   
  
  
     /** To get/set the required bestZeit  */
  def bestZeit = _bestZeit
  def bestZeit_=(value: Int): Unit = {    
    _bestZeit = value
  }     
  
  
     /** To get/set the required merchGrp  */
    def merchGrp  = _merchGrp 
  def merchGrp_=(value: String): Unit = {   
    _merchGrp = value
  } 

     /** To get/set the required taxClass  */
  def taxClass = _taxClass
  def taxClass_=(value: String): Unit = {   
    _taxClass = value
  }   

     /** To get/set the required hklBez  */
  def hklBez = _hklBez
  def hklBez_=(value: String): Unit = {   
    _hklBez = value
  }     
  
  
  
   /** To get/set the required klbm  */
  def klbm = _klbm
  def klbm_=(value: Float): Unit = {    
    _klbm = value
  }   
  
  
  def sqsBoxes = _sqsBoxes
  def sqsBoxes_=(value: Float): Unit = {    
    _sqsBoxes = value
  }   
  
  def sqsDMS = _sqsDMS
  def sqsDMS_=(value: Float): Unit = {    
    _sqsDMS = value
  }   
  
  def sqsSB = _sqsSB
  def sqsSB_=(value: Float): Unit = {    
    _sqsSB = value
  }   
  
  
  def asstCode = _asstCode
  def asstCode_=(value: String): Unit = {    
    _asstCode = value
  }  

    /** To get/set the required maxSplitAtArtLevel  */
  def maxSplitAtArtLevel = _maxSplitAtArtLevel
  def maxSplitAtArtLevel_=(value: Int): Unit = {    
    _maxSplitAtArtLevel = value
  } 
 
  def getIsSlowMovingArticle = _isSlowMovingArticle
  def setIsSlowMovingArticle_=(value: Boolean): Unit = {
    _isSlowMovingArticle = value
  }
  /*setters and getters for expiry days*/
  def getExpiryDays = _expiryDays
  def setExpiryDays_=(value: String): Unit = {
    _expiryDays = value
  }
  
      /** To get/set the required zb_t_markt_best_temp_xd.markt_best_temp_xd_id  */
  def parentId1 = _parentId1
  def parentId1_=(value: Long): Unit = {    
    _parentId1 = value
  } 

  
  /** To get/set the required zb_t_markt_best_temp_xd.markt_best_temp_xd_id  */
  def parentId2 = _parentId2
  def parentId2_=(value: Long): Unit = {    
    _parentId2 = value
  }   
  
  /** To get/set the KGPIECE value  */
  def getbcCode = bcCode
  def setbcCode_= (value: Int): Unit = {   
    bcCode = value
  }
  def getprocCode = procCode
  def setprocCode_= (value: Int): Unit = {   
    procCode = value
  }

  def getKgPiece = kgPiece
  def setKgPiece_= (value: Int): Unit = {   
    kgPiece = value
  }
  
  /** To get/set the IBC Status  */
  var isIBCArt = false
  def getIBCArt = isIBCArt
  def setIBCArt_=(b: JBoolean): Unit = {
    isIBCArt = b
  }
  
  /** To get/set the IBC modified date status  */
  var isIBCtdy = false
  def getIBCtdy = isIBCtdy
  def setIBCtdy_=(b: JBoolean): Unit = {
    isIBCtdy = b
  }
      /** To get/set the required va  */
  def va = _va
  def va_=(value: String): Unit = {   
    _va = value
  }   

  
    /** To get/set the required margin  */
  def margin = _margin
  def margin_=(value: Float): Unit = {    
    _margin = value
  }   
    
    
  /** To get/set the required todayPrice  */
    def ekBuyPriceToday = _ekBuyPriceToday
  def ekBuyPriceToday_=(value: Float): Unit = {   
    _ekBuyPriceToday = value
  }      


  /** To get/set the required vkPricetoday  */
    def vkSellPrice = _vkSellPriceToday
  def vkSellPrice_=(value: Float): Unit = {   
    _vkSellPriceToday= value
  }  
    
    
  /** To get/set the required vkPricedd1  */
    def vkSellPriceDD1 = _vkSellPriceDD1
  def vkSellPriceDD1_=(value: Float): Unit = {    
    _vkSellPriceDD1= value
  }   
    
    
  /** To get/set the required vkPricedd2  */
    def vkSellPriceDD2 = _vkSellPriceDD2
  def vkSellPriceDD2_=(value: Float): Unit = {    
    _vkSellPriceDD2= value
  }     
    
    

      /** To get/set the required openDelQtyCurrMonth  */
    def openDelQtyCurrMonth = _openDelQtyCurrMonth
  def openDelQtyCurrMonth_=(value: Float): Unit = {   
    _openDelQtyCurrMonth= value
  }  
    

          /** To get/set the required storeStock  */
    def storeStock = _storeStock
  def storeStock_=(value: Float): Unit = {    
    _storeStock= value
  } 
    
            /** To get/set the required storeStock  */
    def storeSales = _storeSales
  def storeSales_=(value: Float): Unit = {    
    _storeSales= value
  } 
    
    
   /** To get/set the required storeOpenStock  */
   def storeOpenStock = _storeOpenStock
  def storeOpenStock_=(value: Float): Unit = {    
    _storeOpenStock= value
  } 

   /** To get/set the required dms from MOVIE  */
     def dms = _dms
     def dms_=(value: Float): Unit = {
    _dms = value
   }  
    
    
    
    /** To get/set the required todayQty  */
    def todayQty = _todayQty
  def todayQty_=(value: Float): Unit = {    
    _todayQty = value
  }  
    
 
    /** To get/set the required futureQty  */
    def futureQty = _futureQty
  def futureQty_=(value: Float): Unit = {   
    _futureQty = value
  }   
    
    
    /** To get/set the required comments  */
    def comments = _comments
  def comments_=(value: Option[String]): Unit = {   
    _comments = value
  }       
  
    
    /** To get/set the required ordStatus1  */
    def ordStatus1 = _ordStatus1
  def ordStatus1_=(value: String): Unit = {   
    _ordStatus1 = value
  }   
    

    /** To get/set the required ordStatus2  */
    def ordStatus2 = _ordStatus2
  def ordStatus2_=(value: String): Unit = {   
    _ordStatus2 = value
  }
    
    def promoType = _promoType
    def promoType_=(value: String){
      _promoType = value
    }

  /** To set the required change type */
  override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state

  } 
  
  /** To set the CFA number  */
  def getCfaNumber  = _cfaNumber
  def setCfaNumber_= (value: Int): Unit = {   
    _cfaNumber = value
  }
  def isCommentEnable():Boolean = ordQty1>0f || ordQty2>0f || ordQty1temp>0f || ordQty2temp>0f
  

  var promoList = ListBuffer[ArticlePromotionEntity]()
  var moveHistoryEntity:SQMoveHistoryEntity = null
  var adlInfoEntity: SQAdlOrderInfoEntity=null
  var salesInfoList = ListBuffer[SQSalesInfoEntity]()
  var openOrdersList = ListBuffer[SQOpenOrderArticleEntity]()
  var extraOpenOrdersList = ListBuffer[SQOpenOrderArticleEntity]()
  var stockSummaryEntity: SQStockSummaryEntity = null
  var selloutDetailsEntity = ListBuffer[SelloutDetailsEntity]()
  var moveWSHistoryEntity = ListBuffer[SQMoveHistoryEntity]()
  
  def DMS = salesInfoList.foldLeft(0f)(_ + _.sales15DaysTot)/15
  
  def isArtEligible4Ord1 = !(isRelease1Done || isCot1Over || ordStatus1 ==RootAppConstants.DSD_ORD_EXPORTED||ordStatus1 ==RootAppConstants.DSD_ORD_RUN)
  def isArtEligible4Ord2 = (_delDay2 != null && !(isRelease2Done || isCot2Over|| ordStatus2 ==RootAppConstants.DSD_ORD_EXPORTED || ordStatus2 ==RootAppConstants.DSD_ORD_RUN))
 
  
  
} 