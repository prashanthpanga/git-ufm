package net.metrosystems.ufm.common.util

import java.math.{ BigDecimal => JBigDecimal }
import java.util.Locale
import scala.annotation.serializable
import scala.runtime.RichFloat
import org.apache.wicket.util.convert.converter.FloatConverter
import javax.naming.{ InitialContext, NamingException }
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.stockorder.entity.StkOrdSelectedFilterEntity
import scala.util.matching.Regex
import net.metrosystems.base.web.RootApp
import java.sql.Connection
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import org.apache.wicket.AttributeModifier
import org.apache.wicket.model.Model
import net.metrosystems.ufm.dsd.entity.DSDOrdSelFilterEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDRoundParamEntity
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import java.io.{ FileInputStream, ObjectOutput, FileOutputStream, FileNotFoundException, ObjectInputStream, BufferedInputStream, ObjectOutputStream }
import java.io.{ BufferedOutputStream, IOException, ObjectInput, OutputStream, InputStream, File }
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.project.entity.ProjectEntity
import scala.collection.mutable.ListBuffer
import scala.math._
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDStoreEntity
import java.text.DecimalFormat
import java.text.NumberFormat
import java.sql.SQLException
import java.sql.{ PreparedStatement}


object UFMUtils {
  var context: InitialContext = null;

  val dMode = JBigDecimal.ROUND_HALF_UP
  
   /* Define number and date formats */
  val df = RootApp.dateFormat
  df.setLenient(false)   // UFM-280: FU (at least 4) - insufficient date validation
  val nf = NumberFormat.getNumberInstance(RootApp.getDBLocale4Number).asInstanceOf[DecimalFormat]
  nf.applyPattern("#,###,##0.00")

  /* Use this for displaying proper rounded float values
   * HINT: Do not use scala.math.BigDecimal for Displaying -as Wicket is not aware of it - without providing your own CONVERTER!
   */
  def RoundFloat2BigDec(value: Float, decimal: Int, mode: Int = dMode,isZeroMoq:Boolean=false) = {
    var bdValue = new JBigDecimal(value)
    if(isZeroMoq){
      bdValue = bdValue.setScale(2, mode)
    }else{
    bdValue = bdValue.setScale(decimal, mode)}
    bdValue
  }

  def RoundFloat(value: Float, decimal: Int, mode: Int = dMode) = {
    RoundFloat2BigDec(value, decimal, mode).floatValue()
  }

  /* Use this for displaying proper rounded double values
   * HINT: Do not use scala.math.BigDecimal for Displaying -as Wicket is not aware of it - without providing your own CONVERTER!
   */
  def RoundDouble2BigDec(value: Double, decimal: Int, mode: Int = dMode) = {
    var bdValue = new JBigDecimal(value)
    bdValue = bdValue.setScale(decimal, mode)
    bdValue
  }

  def RoundDouble(value: Double, decimal: Int, mode: Int = dMode) = {
    RoundDouble2BigDec(value, decimal, mode).doubleValue()

  }

  def RoundFloatOption(value: Option[Float], decimal: Int) = {
    if (value != None) RoundFloat(value.get, decimal) else None
  }

  def getContext() = {
    try {
      context = new InitialContext()
    } catch {
      case ne: NamingException => log.error("Can't create Context. Naming Exception" , ne)
      case e: Exception => log.error("Exception.." ,e)
    }
    context
  }
  
  //request id generation for logger
   def getRandomNumber(): String = {
    val r = new scala.util.Random
    scala.math.abs(r.nextInt()).toString
  }
   
   def getTwoDicimal1(value: Float) = {
    //(Math.floor(value * 10) / 10).toFloat;
       round(value*100).toFloat / 100
  }


  /**
   * To get the float  object by taking the float string object .
   */
  def getFloatOption(floatStr: String, locale: Locale): Option[Float] = {
    var floatResult: Option[Float] = None
    log.debug(" getFloatOption ::floatStr =>" + floatStr + " locale:" + locale)
    try {
      if (floatStr != null && !(floatStr.trim().equals(""))) {

        //floatResult = Some( floatStr.toFloat)
        floatResult = Some(parse(floatStr, locale))

      }
    } catch {
      case e: Exception => e
    }
    log.debug(" getFloatOption ::floatResult =>" + floatResult)
    floatResult
  } //end of getFloatOption

  def parse(s: String, locale: Locale): Float = {
    val converter = new FloatConverter()
    var result: Float = 0
    var tmpStr = ""
    try {

      /*
	         * This will handle  based on the DB locale Number Format
	         */
      if (s != null && !s.equals("")) {
        //  replace groupping separator with empty 
        if (locale.getCountry().equalsIgnoreCase("US")) tmpStr = s.replace(",", "").replace(" ", "")
        else tmpStr = s.replace(".", "").replace(" ", "")

        result = converter.convertToObject(tmpStr, locale)
      }

      result

    } catch {
      case e: Exception => throw new NumberFormatException()
    }
  }

  /** To get the deep copy of a given object */
  def deepCopy[A](a: A)(implicit m: reflect.Manifest[A]): A = util.Marshal.load[A](util.Marshal.dump(a))

  def getIndexOfFirstRegExMatch (stringValue : String, regEx : Regex) : Int = {
    val matchFound = regEx.findFirstMatchIn(stringValue)
    if (matchFound.isDefined) stringValue.indexOf(matchFound.get.toString) else -1
  }

  def getSubStringBeforeFirstRegExMatch (stringValue : String, regEx : Regex) : String = {
    val index = getIndexOfFirstRegExMatch(stringValue, regEx)
    if (index != -1 ) stringValue.substring(0,index) else ""
  }
  
  def getsubStr(searchStr: String): String = {
    val regPattern = new Regex("[0-9]")
    var resultStr = ""
    /*selected article  description taken over to the exchangeble article search criteria for description filed */
    val pat = regPattern.findFirstMatchIn(searchStr)
    if (pat != None) {
      resultStr = "%" + searchStr.substring(0, searchStr.indexOf(pat.get.toString())).trim() + "%"
    } else {
      resultStr = "%" + searchStr + "%"
    }
    resultStr
  } // end of getsubStr

  /**
   * To get the spit string
   * Ex: 1, 2; 3  Will get 1,2,3 string
   */
  def doSplit(strParam: String): String = {
    var res = new StringBuffer()
    val wordsArray = strParam.trim().split("[ ,;]+")
    for (word <- wordsArray) res.append(word + ",")
    res.deleteCharAt(res.lastIndexOf(","))
    res.toString()
  }

  /**
   *  Rounding MOQ
   */
  def getRounded2MOQ(dist: Float, moq: Float, moqFlag: Boolean,isZeroMoq:Boolean= false) = {
    var tDist = dist
    if(!isZeroMoq){
    if (moqFlag) {
      // we need to multiply the float values to get them to a whole number as else the modulo 
      // may return a value unequal to 0 although it normally is a multiple!
      // see further explanation in the RootAppConstants class!
      val rem = getOneDicimal(((dist*RootAppConstants.DECIMAL_PLACES_MULTIPLIER) % (moq*RootAppConstants.DECIMAL_PLACES_MULTIPLIER))/RootAppConstants.DECIMAL_PLACES_MULTIPLIER)
      if (rem != 0) tDist = tDist - rem + moq
    } else {
      val rem = getOneDicimal(dist % 1f)
      if (rem != 0) tDist = tDist - rem + 1f
    }}
    tDist
  } // end of getRounded2MOQ
  
    def getRounded2MOQWithFactor(dist: Float, moq: Float, moqFlag: Boolean) = {
    val roundVal = if(moqFlag)UFMUtils.getRounded2MOQ(dist, moq, moqFlag) 
    else if(!moqFlag && dist<= moq) moq else dist
    roundVal
  }

  /**
   *  Rounding MOQ
   */
/*  def getRounded2MOQNew(dist: Float, moq: Float, moqFlag: Boolean) = {
    var tDist = dist
    var tCurrentMultiplier = dist/moq
    if (moqFlag) {
      // we need to multiply the float values to get them to a whole number as else the modulo 
      // may return a value unequal to 0 although it normally is a multiple!
      // see further explanation in the RootAppConstants class!
      if (math.floor(tCurrentMultiplier) == tCurrentMultiplier) {
        tDist = tCurrentMultiplier*moq 
      } else {
        tDist = (math.ceil(tCurrentMultiplier)*moq).toFloat
      }
    } else {
      val rem = getOneDicimal(dist % 1f)
      if (rem != 0) tDist = tDist - rem + 1f
    }
    tDist
  } */
  
  def getRounded2MOQNew(dist: Float, moq: Float, moqFlag: Boolean) = {
    var tDist = dist
    var tCurrentMultiplier = math.round((dist / moq)*100.0f)/100.0f  // dist / moq
    if (moqFlag) {
      // we need to multiply the float values to get them to a whole number as else the modulo 
      // may return a value unequal to 0 although it normally is a multiple!
      // see further explanation in the RootAppConstants class!
      if (math.floor(tCurrentMultiplier) == tCurrentMultiplier) {
        tDist = tCurrentMultiplier * moq
      } else {
           tDist = (math.ceil(tCurrentMultiplier) * moq).toFloat
     }
    } else {
      val rem = getOneDicimal(dist % 1f)
      if (rem != 0) tDist = tDist - rem + 1f
    }
    tDist
  }

  // end of getRounded2MOQ
  
  /**
   * To round the 
   * */

  def roundQtyToMoqBasedonPercForBBD(dist: Float, moq: Float, moqFlag: Boolean, reqPerc: Float) = {
    val availPerc = Round(((dist % moq * 100) / moq), 2)

    if (reqPerc > 0 && availPerc >= reqPerc) {
      if (moqFlag) getRounded2MOQNew(dist, moq, moqFlag)
      else if (!moqFlag && dist < moq) moq
      else getCeiled2MOQ(dist,moq,moqFlag)
    } else getCeiled2MOQ(dist,moq,moqFlag)
    

  }
  
   def getCeiled2MOQ(dist: Float, moq: Float, moqFlag: Boolean) = {
    var tDist = dist
    var rem = 0f
    if (moqFlag) {
      rem = getOneDicimal((dist - moq) % moq)
    } else {
      rem = getOneDicimal((dist - 1f) % 1f)
    }
    tDist = { if (rem >= 0) getOneDicimal(tDist - rem) else 0f }
    tDist
  }
  
  def roundQtyToMoqBasedonPerc(dist: Float, moq: Float, moqFlag: Boolean, reqPerc: Float) = {
    val availPerc = Round(((dist % moq * 100) / moq), 2)

    if (reqPerc > 0 && availPerc >= reqPerc) {
      if (moqFlag) getRounded2MOQNew(dist, moq, moqFlag)
      else if (!moqFlag && dist < moq) moq
      else dist
    } else dist

  }
  
  def maxAllowedQtyBasedOnPerc(moq: Float, moqFlag: Boolean, reqPerc: Float) = { 
     if(reqPerc > 0)Round(moq-((moq*reqPerc)/100), 2) else 0 
  }

  /*To calculate store distribution percentage*/
  def getStoreDistPercentage(singleStoreShare: Float, allStoresShare: Float): Float = {
    val res = Round((((singleStoreShare) / (allStoresShare)) * RootAppConstants.DECIMAL_PLACES_MULTIPLIER), 2)
    res
  }
  
  /**
   *  To round the given value based on dc, supplier moq and orderfactor.
   */
  def getRounded2DCSuppMOQ(parms: OMXDRoundParamEntity) = {
    val dist = parms.dist; val dcMoq = parms.dcMoq; val dcOrdFactor = parms.dcOrdFactor
    val suppMoq = parms.suppMoq; val suppOrdFactor = parms.suppOrdFactor
    var tDist = dist

    if (dcOrdFactor && suppOrdFactor) {
      var reqMoq = if (suppMoq % dcMoq == 0f) suppMoq else (lcmm(ListBuffer(dcMoq, suppMoq)))
      val rem = getOneDicimal(dist % dcMoq)
      if (rem != 0) tDist = tDist - rem + dcMoq

      (tDist < reqMoq) match {
        case true => tDist = reqMoq
        case _ => {
          val rem = getOneDicimal(tDist % reqMoq)
          if (rem != 0) tDist = tDist - rem + reqMoq
        }
      }
    } else if (dcOrdFactor && !suppOrdFactor) {
      val rem = getOneDicimal(dist % dcMoq)
      if (rem != 0) tDist = tDist - rem + dcMoq

      (tDist < suppMoq) match {
        case true => {
          tDist = suppMoq
          val rem = getOneDicimal(tDist % dcMoq)
          if (rem != 0) tDist = tDist - rem + dcMoq
        }
        case _ => { /* Nothing to do */ }
      }
    } else if (!dcOrdFactor && suppOrdFactor) {
      val rem = getOneDicimal(dist % suppMoq)
      if (rem != 0) tDist = tDist - rem + suppMoq
    } else {
      if (tDist < suppMoq) tDist = suppMoq
    }

    tDist
  } // end of getRounded2MOQ

  /**
   * Find the Lcm of list of the values
   * It can handle even if MOQ value contains Decimals values also
   */
  def lcmm(a: ListBuffer[Float]) = (a.map(ele => (getOneDicimal(ele * 100))).reduce(lcm)) / 100

  /**
   * Find the Lcm of two values
   * It can handle only MOQ values does not contain Decimals values
   */
  private def lcm(a: Float, b: Float) = (a * b).abs / gcd(a, b)
  def gcd(a: Float, b: Float): Float = if (b == 0) a.abs else gcd(b, a % b)

  /**
   * Get Decimal function
   */
  def getOneDicimal(value: Float) = {
    Round(value, 1)
    //    round(value*10).toFloat / 10
  }
  
  /**
   * Get Decimal function
   */
  def getOneDicimalFunction(value: Float) = {
    import scala.math._
    round(value * 10000).toFloat / 10000
  } // end of getOneDicimal   


  def Round(value: Float, decimal: Int) = {
    val p = pow(10, decimal).toFloat
    val result = round(value * p) / p
    result
  }

  //This method is used to log the information in the database log table zb_t_Meldungen 
  def log2db(typInfo: String, logInfo: String, level: String = "I", con: Connection = null) = {
    RootApp.glue.insertZB_T_Meldungen(typInfo, logInfo, level, con)
  }

  /**
   * To set the blue bold color font to selected row.
   */
  def getBlueBoldAttModifier(): AttributeModifier = {
    var style = "color:blue;font-weight:bold;"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   * To set the red color font to unselected row.
   */
  def getRedAttModifier(): AttributeModifier = {
    var style = "color:red;"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   * To set the red bold color font to unselected row.
   */
  def getRedBoldAttModifier(): AttributeModifier = {
    var style = "color:red;font-weight:bold;"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   * To set the green bold color font to selected row.
   */
  def getGreenBoldAttModifier(): AttributeModifier = {
    var style = "color:green;font-weight:bold;"
    new AttributeModifier("style", new Model[String](style))
  }
  
   /**
   * To set the pink bold color font to selected row.
   */
  def getPinkBoldAttModifier(): AttributeModifier = {
    var style = "color:deeppink;font-weight:bold;"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   * To set the back/default color font to selected row.
   */
  def getDefaultAttModifier(): AttributeModifier = {
    var style = "color:black;"
    new AttributeModifier("style", new Model[String](style))
  }

  /** checking the number validity */
  def checkIfNumber(str: String): Boolean = {
    var isNum = true
    try {
      Integer.parseInt(str)
    } catch {
      case ex: NumberFormatException => isNum = false
      case _: NumberFormatException => isNum = false
    }
    isNum
  } // end of checkIfNumber
  
   
  def checkIfLong(str: String): Boolean = {
    var isNum = true
    try { 
      str.toLong
    } catch {
      case ex: NumberFormatException => isNum = false
      case _: NumberFormatException => isNum = false
    }
    isNum
  } // end of checkIfLong

   /** checking the date formatt */
  
  def checkIfDate(str: String): Boolean = {
    var isDate = true
    try {
      df.parse(str.trim)
    } catch {
      case ex:Exception  => isDate = false
      case _: Throwable => isDate = false
    }
    isDate
  } // end of checkIfDate
  
   /** checking the number validity */
  def checkIfOrderQty(str: String): Boolean = {
    var isNum = true
    try {
     val ordQty= nf.parse(str.trim)
     if(ordQty.floatValue()<0f){
       isNum=false
     }
    } catch {
      case ex: NumberFormatException => isNum = false
      case _: Throwable => isNum = false
    }
    isNum
  } // end of checkIfOrderQty
  
  /* Writing the serializable objects to file system */
  def wirteAfticleInfoToFile(ls: List[Any]): Unit = {
    try {
      val localCacheFileName = ls.headOption.get.isInstanceOf[ArticleInfoEntity] match {
        case true => localCacheFileName_Art
        case false => localCacheFileName_ArtDcSt
      }

      val file = new FileOutputStream(localCacheFileName)
      val buffer = new BufferedOutputStream(file)
      val output = new ObjectOutputStream(buffer)
      try {
        output.writeObject(ls)
      } finally {
        output.close()
      }
    } catch {
      case io: IOException => log.error("Cannot perform wirte operation." , io)
      case _: Throwable => log.debug("Cannot perform wirte operation.")
    }

  } //end of wirteAfticleInfoToFile
  //read the serialized objects from file
  def readArticleInfoFromFile(info: String): List[Any] = {
    var artList = List[Any]()
    /* Deserialize the C:\\INIT\\ArticleInfo.ser file */
    try {
      val localCacheFileName = info match {
        case RootAppConstants.ART_INFO => localCacheFileName_Art
        case RootAppConstants.ART_DC_STORE_INFO => localCacheFileName_ArtDcSt
      }
      val file: InputStream = new FileInputStream(localCacheFileName)
      val buffer: InputStream = new BufferedInputStream(file)
      val input: ObjectInput = new ObjectInputStream(buffer)
      log.debug("Reading Article info from local file: " + localCacheFileName)
      try {
        //Deserialize the hashmap
        //artList = input.readObject().asInstanceOf[List[ArticleInfoEntity]]
        artList = input.readObject().asInstanceOf[List[Any]]

      } finally {
        input.close()
      }
    } catch {
      case ex: ClassNotFoundException => log.error("Cannot perform file reading. Class not found." , ex)
      case fn: FileNotFoundException => log.error("File not exists ..... ")
      case io: IOException => log.error("Cannot perform file reading." , io)
      case e: Exception => log.error("Cannot perform file reading." ,e)
      case _: Throwable => log.debug("Cannot perform input.")
    }
    artList
  } //end of readArticleInfoFromFile

  val localCacheFileName_Art = scala.util.Properties.envOrElse("OS_DEFAULT", "V:") + File.separator + RootApp.dbName + "_Art_Info.ser"

  val localCacheFileName_ArtDcSt = scala.util.Properties.envOrElse("OS_DEFAULT", "V:") + File.separator + RootApp.dbName + "_Art_Dc_Info.ser"

  def trim(str: String, length: Int) = {
    if (str != null && str.length() > length) str.substring(0, length - 1) else str
  }

  /**To get merchandise group value  based on coms order number*/
  def getMerchGrpBasedOnCOMSOrderNum(merchGrp: String, merchGrp1: String, comsOrdNum: Int = 3): Int = {
    var retVal = 0
    try {
      if (merchGrp != null && merchGrp1 != null) {
        val m1 = merchGrp.split("/").toList
        val m2 = merchGrp1.split("/").toList

        if (m1.size == 3 && m2.size == 3) {

          retVal = m1(0).toInt.compareTo(m2(0).toInt)
          if (retVal == 0 && (comsOrdNum == 5 || comsOrdNum == 7)) {
            retVal = m1(1).toInt.compareTo(m2(1).toInt)
            if (retVal == 0 && comsOrdNum == 7) {
              retVal = m1(2).toInt.compareTo(m2(2).toInt)
            }

          }

        }
      }

    } catch {
      case e: Exception => log.error("getMerchGrpBasedOnCOMSOrderNum failed () -> ", e)
    }
    retVal
  }
  
  def getDeviationPercentage(preValue:Float, currValue:Float)={
    var per = 0f
    try{
    per = if(preValue==0) 100 else (((currValue - preValue) * 100) / preValue).abs
    }catch{
      case ex:Exception => log.error("Failed to calculate DeviationPercentage ", ex)
    }
    per
  }
  def getPrePalNPosPalFactor(palFactor: Int, OrdQty: Float): (Float, Float) = {

    var lower: Float = 0.0f
    var upper: Float = palFactor
    if (palFactor != 0) {
      val rem = OrdQty % palFactor
      val divisor = (OrdQty / palFactor).toInt

      lower = divisor * palFactor

      upper = (divisor + 1) * palFactor
    }

    (lower, upper)
  }
  
   
   /**
   * This method is used to get the UFM price
   */
  def getUfmPrice(artNr: Int, varNr: Int, gebi: Int, supplier:Int,con: Connection):BigDecimal = {
    var rs: java.sql.ResultSet = null
    var price: BigDecimal=0.00;
    var pstmt: PreparedStatement = null
    try {
      log.debug(" sqlTogetUfmPrice=> " + getUfmPrice)
      pstmt = con.prepareStatement(getUfmPrice)
      pstmt.setInt(1, artNr)
      pstmt.setInt(2, varNr) 
      pstmt.setInt(3, gebi)
      pstmt.setInt(4, supplier)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        price = rs.getBigDecimal("price")
      } //end of while      
    } catch {
      case sqlE: SQLException => {
        log.error(" UFMUtils() => getUfmPrice()  Getting  getUfmPrice  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("UFMUtils() =>  getUfmPrice()  Getting  getUfmPrice failed :" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt!=null) pstmt.close()
    } //end of try
    price
  } //end of getUfmPrice 
  
  /*To get STOC_FULLTEXT status */
  def getsortFullText(artNr:Int,varNr:Int,puar:Int): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      getsortTextFull(puar)
      getLangProcTemp(puar)
      if(getsortTextFull(puar)!="" && getLangProcTemp(puar) != ""){
      var sortFullTextQueryforStoc="SELECT "+getsortTextFull(puar)+" FROM ma_hier_var_prs_txt_dat WHERE "+getLangProcTemp(puar)+sortFullTextQuery
      pstmt = con.prepareStatement(sortFullTextQueryforStoc)
      pstmt.setInt(1,artNr)
      pstmt.setInt(2,varNr)
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getString(1)
      }
      if(rs !=null) rs.close()
    }
    }catch {
      case sqlE: SQLException => {
        log.error("getsortFullTextCheck() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getsortFullTextCheck() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of STOC_FULLTEXT
  
  var fullsorttext=""
   var processtemplan=""
  
   /*To get text fields required to display full sort text  */
  def getsortTextFull(puar:Int): String = {
      var fulltextStr=RootApp.sortFullTextCheck(puar)
      var finaltext=""
      if(fulltextStr!=null){
      var splitArray=fulltextStr.split("-")
      if(splitArray.length!=0){
      for(i<-3 until splitArray.length){
        if(i<splitArray.length-1){
         finaltext+=" nvl(text_feld"+splitArray(i)+", 'n.a') || ',' || "
        }
        else{
          finaltext+="nvl(text_feld"+ splitArray(i) +", 'n.a') "
        }
      }
      
         
      }
      
      fullsorttext=finaltext
      }
      
       finaltext
      
  } // end of the method
  
   
  /*To get language,process,template to display sort text  */
  def getLangProcTemp(puar:Int): String = {
     
      var fulltextStr=RootApp.sortFullTextCheck(puar)
      var finaltext=""
      if(fulltextStr!=null){
      var splitArray=fulltextStr.split("-")
      var language=""
      var process=0
      var template=0
      
      if(splitArray.length!=0 && splitArray.length>=2 ){
          language = splitArray(0)
          process =  splitArray(1).toInt
          template = splitArray(2).toInt
      }
        
          finaltext+=" prozess ="+process+" AND template_nr ="+template+" AND sprach_kz ='"+language.toUpperCase()+"' "
        
         
       processtemplan=finaltext
      }
       finaltext
      
  } // end of the method   
  
  val sortFullTextQuery=""" 
    
    AND trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis
    AND ( art_nr, var ) IN (
        SELECT
            art_nr, var
        FROM
            zb_projektartikel_xd
        WHERE
            trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis
    )
    and art_nr in ( ?) 
    and var in ( ?)
    """
  
  //Getting UFM Price from Zb_Avg_Supplier_Price
  val getUfmPrice=""" 
                  select price from zb_avg_supplier_price where art_nr=? 
                  and var=? 
                  and gebi_nr=? 
                  and lief_nr=?
    """
}

class UFMUtils {

  val ctx = UFMUtils.getContext()

  /**
   * This method is used to post the necessary data to launch the
   * Supplier Communication
   */

  def postCommunicationData(scHead: String, scOrders: String, mode: String, user: String) = {
    val uid = user
    try {
      ctx.unbind(uid + "_SC_MODE")
      ctx.rebind(uid + "_SC_MODE", mode)
      ctx.unbind(uid + "_SC_HEAD")
      ctx.rebind(uid + "_SC_HEAD", scHead)
      ctx.unbind(uid + "_SC_ORD")
      ctx.rebind(uid + "_SC_ORD", scOrders)

    } catch {
      case ne: NamingException => {
        try {
          ctx.bind(uid + "_SC_MODE", mode)
          ctx.bind(uid + "_SC_HEAD", scHead)
          ctx.bind(uid + "_SC_ORD", scOrders)
        } catch {
          case e: Exception => log.error("postCommunicationData()-> " ,e);
        }
      }

    }
  }

  /**
   * This method is used to preserve the stock order filter data entity
   * while calling the supplier communication
   */

  def setStockAssignFilter(user: String, stkFilter: StkOrdSelectedFilterEntity) = {
    try {
      ctx.unbind(user + "_STOC_FILTER")
      ctx.rebind(user + "_STOC_FILTER", stkFilter)
    } catch {
      case ne: NamingException => {
        try {
          ctx.bind(user + "_STOC_FILTER", stkFilter)
        } catch {
          case e: Exception => log.error("setStockAssignFilter()-> " ,e)
        }
      }
    }
  }

  /**
   * This method is used to retrieve the stock order filter data entity
   * while return from supplier communication
   */
  def getStockAssignFilter(user: String): StkOrdSelectedFilterEntity = {
    var stockOrderFilter: StkOrdSelectedFilterEntity = null
    try {
      stockOrderFilter = ctx.lookup(user + "_STOC_FILTER").asInstanceOf[StkOrdSelectedFilterEntity]
      ctx.unbind(user + "_STOC_FILTER")
    } catch {
      case ne: NamingException => log.debug("getStockAssignFilter()-> _STOC_FILTER name not found. No action required...")
      case e: Exception => log.error("getStockAssignFilter()-> " ,e)
    }
    stockOrderFilter
  }

  /**
   * This method is used to preserve the Order Maintenance filter entity
   * while calling the supplier communication
   */

  def setOrderMaintenanceFilter(user: String, omFilter: Option[OMFilterEntity]) = {
    try {
      ctx.unbind(user + "_OM_FILTER")
      ctx.rebind(user + "_OM_FILTER", omFilter)
    } catch {
      case ne: NamingException => {
        try {
          ctx.bind(user + "_OM_FILTER", omFilter)
        } catch {
          case e: Exception => log.error("setOrderMaintenanceFilter()-> " ,e);
        }
      }
    }
  } //end of setOrderMaintenanceFilter

  /**
   * This method is used to retrieve the Order Maintenance filter entity
   * while return from supplier communication
   */
  def getOrderMaintenanceFilter(user: String): Option[OMFilterEntity] = {
    var omFlEntity: Option[OMFilterEntity] = None
    try {
      omFlEntity = ctx.lookup(user + "_OM_FILTER").asInstanceOf[Option[OMFilterEntity]]
      ctx.unbind(user + "_OM_FILTER")
    } catch {
      case ne: NamingException => log.debug("getOrderMaintenanceFilter()-> _OM_FILTER name not found. No action required...")
      case e: Exception => log.error("getOrderMaintenanceFilter()-> " ,e)
    }
    omFlEntity
  } //end of getOrderMaintenanceFilte 

  /**
   * This method is used to preserve the DSD Order filter entity
   * while calling the supplier communication
   */
  def setDSDAssignFilter(user: String, dsdFilter: DSDOrdSelFilterEntity) = {
    try {
      ctx.unbind(user + "_DSD_FILTER")
      ctx.rebind(user + "_DSD_FILTER", dsdFilter)
    } catch {
      case ne: NamingException => {
        try {
          ctx.bind(user + "_DSD_FILTER", dsdFilter)
        } catch {
          case e: Exception => log.error("setDSDAssignFilter()-> " ,e)
        }
      }
    }
  } //end of setDSDAssignFilter

  /**
   * This method is used to retrieve the DSD Order filter entity
   * while returning from supplier communication
   */
  def getDSDAssignFilter(user: String): DSDOrdSelFilterEntity = {
    var dsdFltrEnty: DSDOrdSelFilterEntity = null
    try {
      dsdFltrEnty = ctx.lookup(user + "_DSD_FILTER").asInstanceOf[DSDOrdSelFilterEntity]
      ctx.unbind(user + "_DSD_FILTER")
    } catch {
      case ne: NamingException => log.debug("getDSDAssignFilter()-> _DSD_FILTER name not found. No action required...")
      case e: Exception => log.error("getDSDAssignFilter()-> " ,e)
    }
    dsdFltrEnty
  }

  def postProjectData(proData:(String,String), user: String) = {
    val uid = user
    try {
      ctx.unbind(uid + "_PRO_DATA")
	  ctx.rebind(uid + "_PRO_DATA", proData._1)
	  ctx.unbind(uid + "_PRO_NAME_DATA")
	  ctx.rebind(uid + "_PRO_NAME_DATA", proData._2)
    } catch {
      case ne: NamingException => {
        try {
	          ctx.bind(uid + "_PRO_DATA", proData._1)
	          ctx.bind(uid + "_PRO_NAME_DATA",proData._2)
        } catch {
          case e: Exception => log.error("postProjectData()-> " ,e)
        }
      }
    }
  }

  def postReportData(reportData:(String,String), user: String) = {
    val uid = user
    try {
      ctx.unbind(uid + "_REPORT_DATA")
	  ctx.rebind(uid + "_REPORT_DATA", reportData._1)
	  ctx.unbind(uid + "_PRO_NAME_DATA")
	  ctx.rebind(uid + "_PRO_NAME_DATA", reportData._2)
    } catch {
      case ne: NamingException => {
        try {
	     ctx.bind(uid + "_REPORT_DATA", reportData._1)
	     ctx.bind(uid + "_PRO_NAME_DATA", reportData._2)
        } catch {
          case e: Exception => log.error("postReportData()-> " ,e)
        }
      }
    }
  }

  /**
   * This method is used to retrieve the selected project entity
   */
  def getProjectData(user: String): ProjectEntity = {
    var proEnty: ProjectEntity = null
    try {
      proEnty = ctx.lookup(user + "_PRO_SEL_ENTITY").asInstanceOf[ProjectEntity]
      //ctx.unbind(user + "_PRO_SEL_ENTITY")
    } catch {
      case ne: NamingException => log.debug("getProjectData()-> _PRO_SEL_ENTITY name not found. No action required...")
      case e: Exception => log.error("getProjectData()-> " ,e)
    }
    proEnty
  }
  
 

  /**
   * This method is used to preserve the Selected project entity
   */

  def setProjectData(user: String, proEnty: ProjectEntity) = {
    try {
      ctx.unbind(user + "_PRO_SEL_ENTITY")
      ctx.rebind(user + "_PRO_SEL_ENTITY", proEnty)
    } catch {
      case ne: NamingException => {
        try {
          ctx.bind(user + "_PRO_SEL_ENTITY", proEnty)
        } catch {
          case e: Exception => log.error("setProjectData()-> " ,e)
        }
      }
    }
  } //end of setProjectData
  
  

}