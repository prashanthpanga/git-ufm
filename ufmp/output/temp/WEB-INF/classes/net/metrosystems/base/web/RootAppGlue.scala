package net.metrosystems.base.web

import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.session.SessionEntity
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.sendmessage.entity.JsonMessageEntity
import net.metrosystems.ufm.sendmessage.MessageJson
import com.google.gson.Gson
import net.metrosystems.base.web.welcome.entity.RecieveMessageEntity
import org.apache.http.client.methods.HttpPost
import org.apache.http.impl.client.HttpClients
import org.apache.http.message.BasicNameValuePair
import org.apache.http.client.entity.UrlEncodedFormEntity
import org.apache.http.util.EntityUtils
import org.apache.http.message.BasicHeader
import org.json.JSONObject
import scala.collection.JavaConverters._
import scala.util.{Try, Success, Failure}
import java.time.Instant
/**
 * To load the session variables from the DB, based on given queries.
 */
@serializable
class RootAppGlue extends DBGlue[SessionEntity] {

  /* Required queries to be executed, to get the related values */
  private val qryDbDateFormat = """select VALUE from nls_session_parameters where parameter = 'NLS_DATE_FORMAT' """
  private val qryDefaultLocale = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'DEFAULT_LOCALE' """
  private val qryDefaultLocaleNumber = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'DEFAULT_LOCALE_FOR_NUMBER' """
  private val qryBBXDLeadTime = """select N_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'CORRECTION_LEADTIME_BBXD' """
  private val qrySunLeadTimeCorr = """select N_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'CONSIDER_SUNDAY_LEADTIME_CORR' """
  private val qrySalesLineID = """select vl_id as VALUE from zb_vl where kz_aktiv = 1 and sub_in_hier_lfd is null """
  private val qrySalesLineHierLfd = """select hier_lfd as VALUE from zb_vl where kz_aktiv = 1 and sub_in_hier_lfd is null """
  private val qrySalesLine = """SELECT VL as VALUE FROM ZB_VL, RT_VL2 WHERE ZB_VL.hier_lfd = RT_VL2.hier_lfd and zb_vl.kz_aktiv=1 and sub_in_hier_lfd is null and trunc(sysdate)  between gueltig_ab and gueltig_bis order by 1  """
  private val qryReportSupressZeroOrders = """select N_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'STORE_REPORT_SUPPRESS_ZERO_ORDERS' """
  private val qryTimeZone = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'TIMEZONE_COUNTRY' """
  private val qryCBExportAllow = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'CB_EXPORT_ALLOW' and user_id='ALL' """
  private val qryProcureCode = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'CONSIDER_PROCUREMENT_CODE_7' """
  private val qryArticleOnline = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'CONSIDER_ARTVARBDLDESC_ONLINE' """
  private val qryMAXProjectSize = """ select N_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'MAX_PROJECT_SIZE'"""  
  private val qryTmpDir = """ SELECT NVL(C_VALUE,'N') as VALUE FROM C02_PARAMETERS  WHERE structure = 'ZB' AND   user_id='ALL' AND   name= 'TMP_DIR' """
  private val qryTestMailAdd = """select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='TEST_EMAIL_ADDRESS'"""
  private val qryTestFaxNum = """select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='TEST_FAX_NUMBER'"""
  private val qryFaxDomain = """select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='FAX_DOMAIN'"""
  private val qryAutoExportStasFromMailAdd = """select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='AUTO_EXPORT_STAS_FROM_EMAIL'"""
  private val qryTestFaxUser = """select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='TEST_FAX_EMAIL_SENDER'"""
  private val qryMailSmtpHost = """select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='SMTP_SRV'"""
  private val qryMailConsiderSmtpHost="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='IS_CONSIDER_SMTP_HOST'"""
  private val qryMailSmtpPort="""select NVL(N_VALUE,'0') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='ASF_ACC_PORT_NO'"""
  private val qryMailSmtpUserID="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='ASF_ACC_USER_ID'"""
  private val qryMailSmtpPassword="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='ASF_ACC_PASSWORD'"""
  private val qryMailSmtpAuthPwdEncryptKey="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='AES_ENCRYPTION_KEY'"""
  private val qryMailSmtpAuthPwdEncryptIV="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='AES_ENCRYPTION_IV'"""
  private val qryiASFileDir = """ select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'FILE_DIR'"""
  private val qryType4DisplayCvalue = """ SELECT C_VALUE as VALUE FROM c02_parameters WHERE STRUCTURE = 'ZB' AND NAME = 'DISPLAYHANDLING4PT'"""
    
  private val qryEdiAllow = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='EDI_EXPORT_ALLOW'"""
  private val qryDIST_GLN_DEFAULT = """ select NVL(N_VALUE,'0') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='DIST_GLN_DEFAULT'"""
  private val qryDIST_GLN_STEERING = """ select NVL(N_VALUE,'0') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='DIST_GLN_STEERING'"""
  private val qryEdiDSDAllow = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='EDI_FOR_DSD_ALLOW'"""
  private val qrySASynchronizedMode = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='SA_SYNC_MODE'"""
  private val qryCompanyAdrSl = """ select NVL(N_VALUE,0) as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='COMPANY_ADR_SL'"""
  private val qryPrmExpOMBBXD = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='EXPORT_OM_BBXD' """
  private val qryPrmExpOMSO = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='EXPORT_OM_SO' """
  private val qryPrmExpOMSD = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='EXPORT_OM_SD' """
    
  private val qryHierLfdVon  = """select NVL(n_value,'-1') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='HIER_LFD_VON' """
  private val qryLocalTmpDir = """select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='LOCAL_TMP_DIR' """
  private val qryFtpSerEdiDir	 = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='FTP_SRV_EDI_DIR' """
  private val qryFtpSerEdiRootDir	 = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='FTP_SRV_EDI_ROOT_DIR' """
  private val qryEdiSendSecure	 = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='EDI_SEND_SECUR' """
  private val qryFtpUser	 = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='FTP_SRV_USER' """
  private val qryFtpSerEdiUrl	 = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='FTP_SRV_EDI' """
  private val qryFtpPwdEdi	 = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='FTP_SRV_PW' """
  private val qryIlnStore	 = """ select NVL(n_value,'-1')  as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='EDI_ILN_STORE_FIXED' """
  private val qryFtpSerSecurePath = """select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='SFTP_SECURITY_PATH'"""
  private val qryIsNewSA = """select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='IS_NEW_SUPPLIER_ASSIGNMENT'"""
  private val qryHoldMDLSExp = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='HOLD_MDLS_EXPORT' """ 
  private val qryBaseOrdNum = """select NVL(N_VALUE,'99000000') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='BEST_NR_ADD'"""
    
  private val qryForSatDelDay	 = """ select NVL(N_VALUE,0) as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='DELIVERYDAY_SATURDAY' """
  private val qryForSunDelDay	 = """ select NVL(N_VALUE,0) as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='DELIVERYDAY_SUNDAY' """
  private val qryforOMDelDayAtMDLSAllow = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='EXPORT_OM_DEL_DAY_EXT_MDLS'"""
  private val qryPrintArtDescInLocalAndEng = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='PRINT_ART_DESC_IN_LOCAL_AND_ENG'"""
    
  private val qryForExpBoxes = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'CONSIDER_EXP_BOXES' """
  private val qryFtpSerVtoUrl = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='FTP_SRV_VTO' """
  private val qryFtpVtoUser = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='FTP_SRV_VTO_USER' """
  private val qryFtpSerVtoDir = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='FTP_SRV_VTO_DIR' """
  private val qryFtpSerVtoRootDir = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='FTP_SRV_VTO_ROOT_DIR' """
  private val qryVtoSendSecure = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='VTO_SEND_SECUR' """
  private val qryTimerStatus = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'UFM_TIMER' """
  private val qryAppServerTimeZone = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'TIMEZONE_APP_SERVER' """
  private val qryDatabaseTimeZone = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'TIMEZONE_DATABASE' """
  private val qryConsiderMrp = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='CONSIDER_MRP' """
  private val qrySpecialText=""" select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='EDI_SPECIAL_TEXT' """
  private val qrySpecialTextEng=""" select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='EDI_SPECIAL_TEXT_ENG' """
  private val qryCountryBasedOnDB = """ select c02k01.C02P01_GET_PAR_C('BD','BD_COUNTRY' )  as VALUE from dual """
  private val qryIsEDINewStructureReq = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'EDI_NEW_STRUCTURE'"""
  private val qryComsOrderBy="""select NVL(N_VALUE,'0') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='COMS_ORDER_NUMBER'"""
  private val qryUFOAttributes="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='CONSIDER_UFO_ATTRIBUTES'"""
  private val qryAutoExportSTASParam="""select NVL(N_VALUE,'0') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='AUTO_EXPORT_STAS'"""
  private val qryexceptionLang = """ select NVL(C_VALUE,'N') as VALUE from c02_parameters where 1=1 and structure = 'ZB' and name = 'EXCEPTION_SPRACHE'  """
  private val qrystartdelayMillis=""" select AUTOEXP_START_TIME as VALUE  from zb_auto_export"""
  private val qryintervalDurationTime=""" select AUTOEXP_INTERVAL_TIME as VALUE  from zb_auto_export"""
  private val qryTradingOfficeType="""select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'TRADINGOFFICE_TYPE'  """
  private val qryUserRole=""" select NVL(C_VALUE,'8,7,6,9,3,4') as VALUE from c02_parameters where 1=1 and structure = 'ZB' and name = 'USER_ACCESS_ROLES' """
  private val qryBuyingEANs="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure='ZB' and name='BUYING_EANS' """
  private val qryBlockArticle=""" select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure = 'ZB' and user_id='ALL' and name='BLOCK_ARTICLES' """
  private val qryEdiQtyInPiece="""select NVL(N_VALUE,'0') as VALUE from c02_parameters where structure='ZB' and name='EDI_QTY_IN_PIECE' """
  private val qryConsiderEdiSuppNew="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure='ZB' and name='CONSIDER_NEW_EDI_SUPP' """
  private val qryPriceDevPercBuyers="""select NVL(N_VALUE,'0') as VALUE from c02_parameters where structure='ZB' and name='PRICE_DEV_PERC_BUYERS'  """
  private val qryPriceDevPercDSD="""select NVL(N_VALUE,'0') as VALUE from c02_parameters where structure='ZB' and name='PRICE_DEV_PERC_DSD'  """
  private val qryMovieURL = """select NVL(C_VALUE,'https://movie.stockservice.metrosystems.net/cache') as VALUE from c02_parameters where  name='CONSIDER_MOVIE_URL' and structure='ZB' """
  private val qryNewMovieURL = """select NVL(C_VALUE,'https://stock-service.movie.metro.digital/v1/cache') as VALUE from c02_parameters where  name='CONSIDER_MOVIE_URL' and structure='ZB' """
  private val qryPriceRequestClipBoard="""select NVL(C_VALUE,'https://clipboards.service-phalanx.metrosystems.net/odin_UfmChangeSalesPrice_requests_PP1') as VALUE from c02_parameters where 1=1 and structure = 'ZB' and name = 'PRICE_REQUEST_CLIPBOARD' """
  private val qryPriceResponseClipBoard="""select NVL(C_VALUE,'https://clipboards.service-phalanx.metrosystems.net/odin_mmsResponse_UfmChangeSalesPrice') as VALUE from c02_parameters where 1=1 and structure = 'ZB' and name = 'PRICE_RESPONSE_CLIPBOARD' """
  private val qrySalespricewebServiceRequest="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure='ZB' and name='SALES_PRICE_WEBSERVICE_REQUEST'"""
  private val qryforMovieReq="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure='ZB' and name='MOVIE_RESPONSE' """
  private val qryforMadoSalesReq="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure='ZB' and name='IS_CONSIDER_MADO_SALES' """
  private val qryForMovieActors = """ select NVL(N_VALUE,'3') as VALUE from c02_parameters where structure='ZB' and name='MOVIE_PARALLEL_ACTORS' """
  private val qryForEDIPrefLang = """ select NVL(C_VALUE, 'N') as VALUE from c02_parameters where structure ='ZB' and name='EDI_ML_DESCRIPTION_LANG' """ 
  private val qryForBUBP = """ select NVL(C_VALUE, 'N') as VALUE from c02_parameters where structure ='ZB' and name='CONSIDER_BUBP_FOR_STK' """
  private val qryForPDF = """ select NVL(C_VALUE, 'N') as VALUE from c02_parameters where structure ='ZB' and name='IS_MULTIPLE_PDF' """
  private val qryForMultipleDaysNR=""" select NVL(C_VALUE, 'N') as VALUE from c02_parameters where structure ='ZB' and name='NR_MULTIPLE_DAYS' """
  private val qryForWS_WISH_EXP=""" select NVL(C_VALUE, 'N') as VALUE from c02_parameters where structure ='ZB' and name='WS_WISH_EXP' """ 
  private val qryforHideDsdPrice="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure='ZB' and name='HIDE_DSD_PRICE'"""
  private val qryforsupressPrice="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure='ZB' and name='IS_CONSIDER_PRICE'"""
  private val qryforconsiderZeroGapBBD="""select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure='ZB' and name='CONSIDER_ZEROGAP_BBD'"""
  private val qryforMovieIdam= """select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure='ZB' and name='CONSIDER_MOVIE_IDAM'"""
  private val qryforSTASType= """select NVL(C_VALUE,'N') as VALUE from c02_parameters where structure='ZB' and name='STAS_TO_STOC'"""
    
  //The below query gives the Country, Product name and db release version and data base name
  //separated by ":"
  private val qryDbInfo = """ 
    SELECT 
    Country || ' : ' || 
    Product_Name || ' : ' ||
    CDM_Major_Release ||'.'|| CDM_Minor_Release ||'.'|| CDM_Version || ' : ' || 
    DB_ALIAS || ' : ' || CDM_ADDITION || ' : ' || Status AS VALUE
    FROM c31_installed_products 
    WHERE trunc(installation_date) = trunc((SELECT MAX(installation_date) FROM c31_installed_products 
    where upper(Product_Name) like '%-ZB%' ))
    and upper(Product_Name) like '%-ZB%' and upper(status) = 'OK'
    """

  //The below query gives the Country, Product name and db release version and data base name
  //separated by ":"
  private val dbNameQry = " select NAME as VALUE from v$containers"

  val dbDateFormat = executeQuery(qryDbDateFormat, Nil).getOrElse("").toString()
  val defaultLocale = executeQuery(qryDefaultLocale, Nil).getOrElse("").toString()
  val defaultLocaleNumber = executeQuery(qryDefaultLocaleNumber, Nil).getOrElse("").toString()
  val dbInfo = executeQuery(qryDbInfo, Nil).getOrElse("").toString()
  //val bbxdLeadTime = executeQuery(qryBBXDLeadTime, Nil).getOrElse("0").toString()
  val sunLeadTimeCorr = executeQuery(qryBBXDLeadTime, Nil).getOrElse("0").toString()
  val dbName = executeQuery(dbNameQry, Nil).getOrElse("").toString()
  val vlID = executeQuery(qrySalesLineID, Nil).getOrElse("-1").toString().toString().toInt
  val vlHierLfd = executeQuery(qrySalesLineHierLfd, Nil).getOrElse("-1").toString().toInt
  val vl = executeQuery(qrySalesLine, Nil).getOrElse("-1").toString().toInt
  val zeroOrders = executeQuery(qryReportSupressZeroOrders, Nil).getOrElse("0").toString()
  val isProcureCode = executeQuery(qryProcureCode, Nil).getOrElse("J").toString()
  val timeZone = executeQuery(qryTimeZone, Nil).getOrElse("").toString()
  val isCBExportAllow = executeQuery(qryCBExportAllow, Nil).getOrElse("N").toString()
  val considerArticleOnline = executeQuery(qryArticleOnline, Nil).getOrElse("N").toString()
  val maxProjectSize = executeQuery(qryMAXProjectSize, Nil).getOrElse("1500").toString().toInt
  val tempDir = executeQuery(qryTmpDir, Nil).getOrElse("N").toString()
  val isTestMailAdd = executeQuery(qryTestMailAdd, Nil).getOrElse("N").toString()
  val isTestFaxNum = executeQuery(qryTestFaxNum, Nil).getOrElse("N").toString()
  val isFaxDomain = executeQuery(qryFaxDomain, Nil).getOrElse("N").toString()
  val isAutoExportStasFromMail= executeQuery(qryAutoExportStasFromMailAdd, Nil).getOrElse("N").toString()
  val isTestFaxUser = executeQuery(qryTestFaxUser, Nil).getOrElse("N").toString()
  val isMailSmtpHost = executeQuery(qryMailSmtpHost, Nil).getOrElse("N").toString()
  val isMailConsiderSmtpHost=executeQuery(qryMailConsiderSmtpHost, Nil).getOrElse("N").toString()
  val isMailSmtpPort= executeQuery(qryMailSmtpPort, Nil).getOrElse("0").toString()
  val isMailSmtpUserID=executeQuery(qryMailSmtpUserID, Nil).getOrElse("N").toString()
  val isMailSmtpPassword=executeQuery(qryMailSmtpPassword, Nil).getOrElse("N").toString()
  val isMailSmtpAuthPwdEncryptKey=executeQuery(qryMailSmtpAuthPwdEncryptKey, Nil).getOrElse("N").toString()
  val isMailSmtpAuthPwdEncryptIV=executeQuery(qryMailSmtpAuthPwdEncryptIV, Nil).getOrElse("N").toString()
  val isEdiAllow = executeQuery(qryEdiAllow, Nil).getOrElse("N").toString()
  val IsDIST_GLN_STEERING = executeQuery(qryDIST_GLN_STEERING, Nil).getOrElse("0").toString()
  val IsDIST_GLN_DEFAULT  = executeQuery(qryDIST_GLN_DEFAULT, Nil).getOrElse("0").toString()
  val isEdiDsdAllow = executeQuery(qryEdiDSDAllow, Nil).getOrElse("N").toString()
  val companyAdrSl = executeQuery(qryCompanyAdrSl, Nil).getOrElse("0").toString()
  val prmExpOMBBXD = executeQuery(qryPrmExpOMBBXD, Nil).getOrElse("N").toString()
  val prmExpOMSO = executeQuery(qryPrmExpOMSO, Nil).getOrElse("N").toString()
  val prmExpOMSD = executeQuery(qryPrmExpOMSD, Nil).getOrElse("N").toString()
  val startdelayMillis = executeQuery(qrystartdelayMillis, Nil).getOrElse("600000").toString().toInt
  val intervalDurationTime = executeQuery(qryintervalDurationTime, Nil).getOrElse("600000").toString().toInt
  val iASFileDir = executeQuery(qryiASFileDir, Nil).getOrElse(RootAppConstants.IAS_FILE_DIR).toString()
  val Type4DisplayCvalue = executeQuery(qryType4DisplayCvalue,Nil).getOrElse("").toString()
  val isSASynchronizedMode = executeQuery(qrySASynchronizedMode, Nil).getOrElse("J").toString()
  val hierLfdVon = executeQuery(qryHierLfdVon, Nil).getOrElse("-1").toString()
  val localTmpDir = executeQuery(qryLocalTmpDir, Nil).getOrElse("N").toString()
  val ftpSerEdiDir = executeQuery(qryFtpSerEdiDir, Nil).getOrElse("N").toString()
  val ftpSerEdiRootDir = executeQuery(qryFtpSerEdiRootDir, Nil).getOrElse("N").toString()
  val ediSendSecure = executeQuery(qryEdiSendSecure, Nil).getOrElse("N").toString()
  val ftpUser = executeQuery(qryFtpUser, Nil).getOrElse("N").toString
  val ftpSerEdiUrl = executeQuery(qryFtpSerEdiUrl, Nil).getOrElse("N").toString()
  val ftpPwdEdi = executeQuery(qryFtpPwdEdi, Nil).getOrElse("N").toString()
  val ilnStore = executeQuery(qryIlnStore, Nil).getOrElse("N").toString()
  val ftpSerSecurePath = executeQuery(qryFtpSerSecurePath, Nil).getOrElse("N").toString()
  val baseOrdNum = executeQuery(qryBaseOrdNum, Nil).getOrElse(99000000).toString()
  val isOMDelDayAtMDLSAllow = executeQuery(qryforOMDelDayAtMDLSAllow, Nil).getOrElse("N").toString()
  val printArtDescInLocalAndEng = executeQuery(qryPrintArtDescInLocalAndEng, Nil).getOrElse("N").toString()
  def bbxdLeadTime = executeQuery(qryBBXDLeadTime, Nil).getOrElse("0").toString()
  def isSaturdayDeliveryDay = executeQuery(qryForSatDelDay, Nil).getOrElse("0").toString()
  def isSundayDeliveryDay = executeQuery(qryForSunDelDay, Nil).getOrElse("0").toString()
  def canHoldMDLSExp = executeQuery(qryHoldMDLSExp, Nil).getOrElse("N").toString()
  def isNewSA = executeQuery(qryIsNewSA, Nil).getOrElse("N").toString()
  val ftpSerVtoUrl = executeQuery(qryFtpSerVtoUrl, Nil).getOrElse("N").toString()
  val ftpVtoUser = executeQuery(qryFtpVtoUser, Nil).getOrElse("N").toString
  val ftpSerVtoDir = executeQuery(qryFtpSerVtoDir, Nil).getOrElse("N").toString()
  val ftpSerVtoRootDir = executeQuery(qryFtpSerVtoRootDir, Nil).getOrElse("N").toString()
  val vtoSendSecure = executeQuery(qryVtoSendSecure, Nil).getOrElse("N").toString()
  val timerStatus = executeQuery(qryTimerStatus, Nil).getOrElse("").toString()
  val appServerTimeZone = executeQuery(qryAppServerTimeZone, Nil).getOrElse("").toString()
  val expBoxes = executeQuery(qryForExpBoxes, Nil).getOrElse("").toString()
  val databaseTimeZone = executeQuery(qryDatabaseTimeZone, Nil).getOrElse("").toString()
  val getSpecialText=executeQuery(qrySpecialText, Nil).getOrElse("N").toString()
  val getSpecialTextEng=executeQuery(qrySpecialTextEng, Nil).getOrElse("N").toString()
  val considerMRP = executeQuery(qryConsiderMrp, Nil).getOrElse("N").toString
  val countryBasedOnDB = executeQuery(qryCountryBasedOnDB, Nil).getOrElse("DE").toString
  val isEDINewStructureReq = executeQuery(qryIsEDINewStructureReq, Nil).getOrElse("N").toString 
  val exceptionLangList=executeQuery(qryexceptionLang,Nil).getOrElse("").toString()
  def comsOrderBy=executeQuery(qryComsOrderBy, Nil).getOrElse("0").toString
  def considerUFOAttributes=executeQuery(qryUFOAttributes, Nil).getOrElse("N").toString
  val autoExportSTASHandleParam=executeQuery(qryAutoExportSTASParam, Nil).getOrElse("0").toString
  val TradingOfficeTypeParam=executeQuery(qryTradingOfficeType, Nil).getOrElse(" ").toString
  def User_Role=executeQuery(qryUserRole, Nil).getOrElse("8,7,6,9,3,4").toString  
  val Buyingeans=executeQuery(qryBuyingEANs, Nil).getOrElse(" ").toString
  val getBlockArticle=executeQuery(qryBlockArticle, Nil).getOrElse("N").toString()
  val ediQtyInPiece=executeQuery(qryEdiQtyInPiece, Nil).getOrElse("0").toString
  def considerEDISuppNew=executeQuery(qryConsiderEdiSuppNew, Nil).getOrElse("N").toString
  val priceDevPercBuyers=executeQuery(qryPriceDevPercBuyers, Nil).getOrElse("0").toString
  val priceDevPercDSD=executeQuery(qryPriceDevPercDSD, Nil).getOrElse("0").toString
  def onlyGREStock(puar: Int) = getConsiderOnlyGREStatus(puar)
  val movieURL = executeQuery(qryMovieURL, Nil).getOrElse("https://movie.stockservice.metrosystems.net/cache").toString()
  val movieNewURL = executeQuery(qryNewMovieURL, Nil).getOrElse("https://stock-service.movie.metro.digital/v1/cache").toString()
  val PRICE_REQUEST_CLIPBOARD=executeQuery(qryPriceRequestClipBoard,Nil).getOrElse("").toString  
  val PRICE_RESPONSE_CLIPBOARD=executeQuery(qryPriceResponseClipBoard,Nil).getOrElse("").toString
  def considerPriceRequestClipBoard=executeQuery(qrySalespricewebServiceRequest, Nil).getOrElse("N").toString
  def considerMovieReq=executeQuery(qryforMovieReq, Nil).getOrElse("N").toString
  def considerMadoSalesReq=executeQuery(qryforMadoSalesReq, Nil).getOrElse("N").toString
  def considerMadoStatusFlagReq=getMadoStatusFlag()
  def isMDLSPrice(puar:Int)=getMdlsPrice(puar)
  def isupdateUfmPrice(puar:Int)=getUpdatePrice(puar)
  def issqsBoxCap(puar:Int)=getsqsBoxCap(puar)
  val isHideDsdPrice=executeQuery(qryforHideDsdPrice, Nil).getOrElse("N").toString
  val supressPrice=executeQuery(qryforsupressPrice, Nil).getOrElse("N").toString
  val isconsiderZeroGapBBD=executeQuery(qryforconsiderZeroGapBBD, Nil).getOrElse("N").toString
  val isMovieIdam = executeQuery(qryforMovieIdam, Nil).getOrElse("N").toString
  def MultiSupplierDataStoc(puar: Int , projectId:Int ) = getMultiSupplierData(puar , projectId)
  val isSTASType=executeQuery(qryforSTASType, Nil).getOrElse("N").toString
  def issortFullTextCheck(puar:Int)=getsortFullTextCheck(puar)
  def isshrinkageStocCheck(puar:Int)= getshrinkageStoc(puar)
  def isshrinkagePriceCheck(puar:Int)= getshrinkagePrice(puar)
  def getShrinkagevalues(artNr:Int,varNr:Int,gebiNr:Int,puar:Int,hierLfd:Int)= getShrinkagevalueGlue(artNr,varNr,gebiNr,puar,hierLfd)
  def getArtikelExchangeSearchTyp(puar: Int) = getArtExchangeSearchType(puar)
  def isDistributionKey(puar:Int)=getDistributionKey(puar)
  def getDistributedStoreList(puar: Int) = getStoreShareValue(puar)
  def getStoreTourList(puar: Int) = getStoreTours(puar)
  def getSplitAndexcludeToursList(puar: Int) = getSplitAndexcludeTours(puar)
  def movieActors = executeQuery(qryForMovieActors, Nil).getOrElse("3").toString
  def prefEDILang = executeQuery(qryForEDIPrefLang, Nil).getOrElse("N").toString
  def bubpCheck= executeQuery(qryForBUBP, Nil).getOrElse("N").toString
  def isMultilplePDF= executeQuery(qryForPDF, Nil).getOrElse("N").toString
  val multipleDaysNR = executeQuery(qryForMultipleDaysNR, Nil).getOrElse("N").toString
  val obu_WS_WISH_EXP = executeQuery(qryForWS_WISH_EXP, Nil).getOrElse("N").toString
 
 /* Glue specific/related methods start */ 
  def defaultMapping = (rs: ResultSet) => SessionEntity(_value = Some(rs.getString("VALUE")))
  def load(id: Int) = loadAll.head
  def loadAll() = _load("", Nil)
  def save(entity: SessionEntity) = _save("", List(entity.value))
  def update(entity: SessionEntity) = {}
  /* Glue related methods end */

  /**
   * Executs the given queries by taking the given parameters,
   * and prepare the hash map which is required for RootSession.
   */
  def executeQuery(query: String, param: List[Any]): Option[Any] = {
    var dbResValue: Option[Any] = None

    try {
      val dbRes = _load(query, param)
      if (dbRes != null && dbRes.size > 0) dbResValue = dbRes.head.value
    } catch {
      case e: SQLException => println("Database Error:, Unable to get the value for a query:" ,e)
      case e: Throwable => {
        println("Unable to fetch the required value for a query:" + query)
      }
    } finally {
      /* Do finally operations here, if required*/
    } //end of try

    dbResValue
  } //end of prepareSession	 

  //This method is used to insert log entries ZB_T_Meldungen from application
  def insertZB_T_Meldungen(typInfo: String, logInfo: String, level: String = "I", sqlCon: Connection = null): Boolean = {
    var result = false
    var isTransactional = true
    val con = if (sqlCon != null) sqlCon else { isTransactional = false; RootApp.datasource.getConnection() }
    try {
      /* insert Log Info in ZB_T_MELDUNGEN */
      var cstmt: CallableStatement = con.prepareCall("{call ZB010K01.log_msg(?,?,?)}")
      cstmt.setString(1, typInfo)
      cstmt.setString(2, logInfo)
      cstmt.setString(3, level)
      cstmt.execute()
      cstmt.close()
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("INSERT ZB_T_MELDUNGEN failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("INSERT ZB_T_MELDUNGEN failed:" ,e)
        throw e
      }
    } finally {
      if (!isTransactional) con.close()
    } //end of try

    result
  }

  /**
   * Check any current day valid project status in IPE, if IPE then it moved to INWORK.
   */
  def getUpdateProjectStatus() = {
    var stmt: CallableStatement = null
    val con = RootApp.datasource.getConnection()
    /** Get the Project Status Information */
    try {
      con.setAutoCommit(false)
      log.debug("Start updateStatus ...")
      stmt = con.prepareCall("{call ZB200K00.projekt_status()}")
      log.debug("UpdateStatus: procedure {call ZB200K00.projekt_status()}")
      // Execute the procedure call
      stmt.execute()
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("UpdateStatus() operation isfailed" ,sqlE)
        con.rollback()
      }
      case e: Exception => {
        log.error("UpdateStatus() operation is failed" ,e)
        con.rollback()
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally
  } //end of getUpdateStatus
/**Auto Export related calls*/
   /* 
 *  getting information of getAutoExpFlag status for automatic export  
*/ 
  def isAutoExportJobStarted(): (Boolean) = {
    val con = RootApp.datasource.getConnection()
    var isAutoExportJobStarted = false
    var pStmt: PreparedStatement = null
    try {
        pStmt = con.prepareStatement("select autoexpflag from ZB_AUTO_EXPORT" )
        
        val rs = pStmt.executeQuery()
        if (rs.next()) {
          if (rs.getInt(1) == 1) isAutoExportJobStarted = true
        }
    } catch {
      case e: Exception => log.error("Error at getAutoExpFlag ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    (isAutoExportJobStarted)
  }
   /* 
 *  getting information of getAutoExpFlag status for automatic export  
*/ 
  def updateAutoExpStatus(value:Int):Unit =  {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    try {
        pStmt = con.prepareStatement("update  ZB_AUTO_EXPORT  set AUTOEXPFLAG = ?, LETZ_AEND_DAT =? where rownum=1" )
        pStmt.setInt(1, value)
        pStmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
        pStmt.executeUpdate()
        if(!con.getAutoCommit())con.commit()
    } catch {
      case e: Exception => log.error("Error at updateAutoExpFlag ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
  }
def UpdateAutoExpReleaseStatus(proID:String,cutOff:Int,flag:Int){
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement =null
    try {
      if(cutOff==1){
       pstmt= con.prepareStatement("update zb_projekte_xd set AUTOEXP_PORT1_STATUS = ? where projekt_xd_id=?") 
       pstmt.setInt(1,flag)
       pstmt.setInt(2,proID.toInt)
      }
      else if(cutOff==2){
      pstmt= con.prepareStatement("update zb_projekte_xd set AUTOEXP_PORT2_STATUS = ? where projekt_xd_id=?")
      pstmt.setInt(1,flag)
      pstmt.setInt(2,proID.toInt)
      }
      pstmt.executeUpdate()
      if(!con.getAutoCommit()) con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("exportProject() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("exportProject() operation is failed ")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
   }



def UpdateAutoExpReleaseStatusTo2(proIDS:String,cutOff:Int,flag:Int){
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement =null
    try {
      if(cutOff==1){
       pstmt= con.prepareStatement("""update zb_projekte_xd set AUTOEXP_PORT1_STATUS = ? where projekt_xd_id in (""" + proIDS + """)""") 
       pstmt.setInt(1,flag)
       }
      else if(cutOff==2){
      pstmt= con.prepareStatement("""update zb_projekte_xd set AUTOEXP_PORT2_STATUS = ? where projekt_xd_id in (""" + proIDS + """)""") 
      pstmt.setInt(1,flag)
      }
      pstmt.executeUpdate()
      if(!con.getAutoCommit()) con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("UpdateAutoExpReleaseStatusTo2() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("UpdateAutoExpReleaseStatusTo2() operation is failed ")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
   }


 def projStatusCheck(proID:String,cutOff:Int):(Boolean, Boolean)={
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement =null
    var proStatusCheck=false
    var proFailureStatusCheck=false
   try {
      if(cutOff==1){
       pstmt= con.prepareStatement("select AUTOEXP_PORT1_STATUS from zb_projekte_xd  where projekt_xd_id=?") 
       pstmt.setInt(1,proID.toInt)
      }
      else if(cutOff==2){
      pstmt= con.prepareStatement("select AUTOEXP_PORT2_STATUS from zb_projekte_xd where projekt_xd_id=?")
      pstmt.setInt(1,proID.toInt)
      }
      var rs=pstmt.executeQuery()
      if (rs.next()) {
          if (rs.getInt(1) == 1) proStatusCheck = true 
          else if(rs.getInt(1) == 4) proFailureStatusCheck=true
        }
        } catch {
      case sqlE: SQLException => {
        log.error("exportProject() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("exportProject() operation is failed ")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } 
   (proStatusCheck,proFailureStatusCheck) 
 }
 
 // To set the flag to 3 so that another container will not pickup actor again at the time of restarting
 def updateMadoSalesStatusFlag():Unit =  {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    try {
        pStmt = con.prepareStatement("update c02_parameters set N_VALUE=? where structure='ZB' and name='MADO_SALES_FLG_STATUS'" )
        pStmt.setInt(1, 3)
        pStmt.executeUpdate()
        if(!con.getAutoCommit())con.commit()
    } catch {
      case e: Exception => log.error("Error at updateAutoExpFlag ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
  }

 /*To get CONSIDER_ONLYGRE status */
  def getConsiderOnlyGREStatus(puar: Int): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      pstmt = con.prepareStatement("select consider_onlygre from zb_eksg_xd where eksg =?")
      pstmt.setInt(1, puar)
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getString(1)
      }
      if(rs !=null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getConsiderOnlyGREStatus() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getConsiderOnlyGREStatus() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of getConsiderOnlyGREStatus
   
  /*To get MDLS_PRICE status */
  def getMdlsPrice(puar: Int): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      pstmt = con.prepareStatement("select MDLS_PRICE from zb_eksg_xd where eksg =?")
      pstmt.setInt(1, puar)
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getString(1)
      }
      if(rs !=null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getMdlsPrice() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getMdlsPrice() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of MDLS_PRICE
  
 //getMadoStatusFlag() to get the mado sales status flag for the container
  def getMadoStatusFlag(): Int = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: Int=0
    try {
      pstmt = con.prepareStatement("select N_VALUE from c02_parameters where structure='ZB' and name='MADO_SALES_FLG_STATUS'")
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getInt(1)
      }
      if(rs !=null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getMadoStatusFlag() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getMadoStatusFlag() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of getMadoStatusFlag
  
   /*To get UPD_PRICE status */
  def getUpdatePrice(puar: Int): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      pstmt = con.prepareStatement("select UPD_PRICE from zb_eksg_xd where eksg =?")
      pstmt.setInt(1, puar)
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getString(1)
      }
      if(rs !=null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getUpdatePrice() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getUpdatePrice() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of UPD_PRICE
  
  /*To get SQS_BOX_CAP status */
  def getsqsBoxCap(puar: Int): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      pstmt = con.prepareStatement("select SQS_BOX_CAP from zb_eksg_xd where eksg =?")
      pstmt.setInt(1, puar)
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getString(1)
      }
      if(rs !=null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getsqsBoxCap() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getsqsBoxCap() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of SQS_BOX_CAP
  
   /*To get STOC_FULLTEXT status */
  def getsortFullTextCheck(puar: Int): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      pstmt = con.prepareStatement("select STOC_FULLTEXT from zb_eksg_xd where eksg =?")
      pstmt.setInt(1, puar)
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getString(1)
      }
      if(rs !=null) rs.close()
    } catch {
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
  
  /*To get shrinkage stoc correction type method */
    def getshrinkageStoc(puar: Int): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      pstmt = con.prepareStatement("select SHRINKAGE_STOC_CORR_TYP from zb_eksg_xd where eksg =?")
      pstmt.setInt(1, puar)
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getString(1)
      }
      if(rs !=null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getshrinkageStoc() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getshrinkageStoc() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of getshrinkageStoc
    
     /*To get shrinkage price correction type method */
    def getshrinkagePrice(puar: Int): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      pstmt = con.prepareStatement("select SHRINKAGE_PRICE_CORR_TYP from zb_eksg_xd where eksg =?")
      pstmt.setInt(1, puar)
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getString(1)
      }
      if(rs !=null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getshrinkagePrice() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getshrinkagePrice() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of getshrinkagePrice
    
     def getShrinkagevalueGlue(artNr:Int,varNr:Int,gebiNr:Int,puar:Int,hierLfd:Int):(Float,Float,Float,Float,Float,Float) = {
   val shrinkageEntityMap = HashMap[Int, Int]()
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    val eksg_xd_id = getEksgXdId(con,puar)
    var SHRINK_PRICE_VAL_28 = 0f
    var SHRINK_PRICE_VAL_7 = 0f
    var SHRINK_STOC_QTY_28 = 0f
    var SHRINK_STOC_VAL_28 = 0f
    var SHRINK_STOC_QTY_7 = 0f
    var SHRINK_STOC_VAL_7 = 0f
    try {
      
        pstmt = con.prepareStatement("select SHRINKAGE_PRICE_VAL_28,SHRINKAGE_PRICE_VAL_7,SHRINKAGE_STOC_QTY_28,SHRINKAGE_STOC_VAL_28,SHRINKAGE_STOC_QTY_7,SHRINKAGE_STOC_VAL_7 from zb_t_markt_sales where trunc(trans_dat) = trunc(sysdate) -1 and art_nr = ? and var = ? and gebi_nr = ? AND hier_lfd = ? and eksg_xd_id = ?")
       pstmt.setInt(1, artNr)
       pstmt.setInt(2, varNr)
       pstmt.setInt(3, gebiNr)
       pstmt.setInt(4, hierLfd)
       pstmt.setInt(5, eksg_xd_id)
       val rs = pstmt.executeQuery()
      if (rs.next()) {
         SHRINK_PRICE_VAL_28 = rs.getFloat(1)
         SHRINK_PRICE_VAL_7 = rs.getFloat(2)
         SHRINK_STOC_QTY_28 = rs.getFloat(3)
         SHRINK_STOC_VAL_28 = rs.getFloat(4)
         SHRINK_STOC_QTY_7 = rs.getFloat(5)
         SHRINK_STOC_VAL_7 = rs.getFloat(6)
      }
        if(rs !=null) rs.close()
    }catch {
      case sqlE: SQLException => {
        log.error("getshrinkage() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getshrinkage() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    (SHRINK_PRICE_VAL_28,SHRINK_PRICE_VAL_7,SHRINK_STOC_QTY_28,SHRINK_STOC_VAL_28,SHRINK_STOC_QTY_7,SHRINK_STOC_VAL_7)

  } // end of getsgStockTot
     
     def getMonthlysalesHistoryvalues(artNr:Int,varNr:Int,gebiNr:Int,puar:Int,hierLfd:Int):(Float,Float,Float,Float,Float,Float,Float,Float) = {
   val shrinkageEntityMap = HashMap[Int, Int]()
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    val eksg_xd_id = getEksgXdId(con,puar)
    var TotalQtyy:Float=0f
    var Qtyy1:Float=0f  
    var Qtyy2:Float=0f
    var Qtyy3:Float=0f
    var TotalQtyPastt:Float=0f
    var Qtyy4:Float=0f
    var Qtyy5:Float=0f
    var Qtyy6:Float=0f
    try {
      
        pstmt = con.prepareStatement(getValuesForMonthlysalesHistory)
       pstmt.setInt(1, artNr)
       pstmt.setInt(2, varNr)
       pstmt.setInt(3, gebiNr)
       pstmt.setInt(4, hierLfd)
       pstmt.setInt(5, eksg_xd_id)
       val rs = pstmt.executeQuery()
      if (rs.next()) {
         TotalQtyy = rs.getFloat(1)
         Qtyy1 = rs.getFloat(2)
         Qtyy2 = rs.getFloat(3)
         Qtyy3 = rs.getFloat(4)
         TotalQtyPastt = rs.getFloat(5)
         Qtyy4 = rs.getFloat(6)
         Qtyy5 = rs.getFloat(7)
         Qtyy6 = rs.getFloat(8)
      }
        if(rs !=null) rs.close()
    }catch {
      case sqlE: SQLException => {
        log.error("getshrinkage() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getshrinkage() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    (TotalQtyy,Qtyy1,Qtyy2,Qtyy3,TotalQtyPastt,Qtyy4,Qtyy5,Qtyy6)

  } 
     

     
     def getDatesMonthlysalesHistoryvalues():(String,String,String,String,String,String,String,String) = {
   val shrinkageEntityMap = HashMap[Int, Int]()
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var currentYearr:String=""
    var Datee1:String=""
    var Datee2:String=""
    var Datee3:String=""
    var pastYearr:String=""
    var Datee4:String=""
    var Datee5:String=""
    var Datee6:String=""

     try {
        pstmt = con.prepareStatement(getDatesForMonthlysalesHistory)
       val rs = pstmt.executeQuery()
      if (rs.next()) {
         currentYearr = rs.getString(1)
         Datee1 = rs.getString(2)
         Datee2 = rs.getString(3)
         Datee3 = rs.getString(4)
         pastYearr = rs.getString(5)
         Datee4 = rs.getString(6)
         Datee5 = rs.getString(7)
         Datee6 = rs.getString(8)
         
      }
        if(rs !=null) rs.close()
    }catch {
      case sqlE: SQLException => {
        log.error("getshrinkage() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getshrinkage() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    (currentYearr,Datee1,Datee2,Datee3,pastYearr,Datee4,Datee5,Datee6)

  } 

     def getEksgXdId(con: Connection,puar:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var eksg_xd_id=0
    try {
      pStmt = con.prepareStatement("select eksg_xd_id from zb_eksg_xd where eksg = ? ")
      pStmt.setInt(1,puar)
      rs = pStmt.executeQuery()
      
      while (rs.next()) {
             
                 eksg_xd_id = rs.getInt("eksg_xd_id")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getEksg:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getEksg:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    eksg_xd_id
 }

  //To get MultiSupplier Data for Stock Order
  def getMultiSupplierData(puar:Int,projectId:Int) = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result = ListBuffer[(Int, Int, Int ,Int ,Int,Int)]()
    var supNr: Int=0
    try {   
      if(projectId==0){
      pstmt = con.prepareStatement(getMultiSupplierQuery)
      pstmt.setInt(1,puar)
      }
      else {
      pstmt = con.prepareStatement(getMultiSupplierQuery + " AND p.projekt_xd_id = ? ")
      pstmt.setInt(1,puar)
      pstmt.setInt(2,projectId)
      }
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result.+=((rs.getInt(1),rs.getInt(2),rs.getInt(3),rs.getInt(4),rs.getInt(5),rs.getInt(6)))
      }
      if(rs !=null) rs.close()
    
    }catch {
      case sqlE: SQLException => {
        log.error("getMultiSupplierData() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getMultiSupplierData() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of getMultiSupplierData
  
  /*To get DIST_KEY status */
  def getDistributionKey(puar: Int): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      pstmt = con.prepareStatement("select DIST_KEY from zb_eksg_xd where eksg =?")
      pstmt.setInt(1, puar)
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getString(1)
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getDistributionKey() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getDistributionKey() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of DIST_KEY
  
  def getUserAssortmentmentsFileupload(): List[AssortmentEntity] = {
    var asstEnty = ListBuffer[AssortmentEntity]()
    val con = RootApp.datasource.getConnection()
    try {
      val queryToExecute = assortmentAdminQuery
      val pstmt = con.prepareStatement(queryToExecute)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        val prjID = rs.getInt("PROJEKT_XD_ID")
        val asstName = rs.getString("ASSORT_NAME")
        val puar = rs.getInt("PUAR")
        val asstType = rs.getInt("ASSORT_TYPE")
        val accessRight = rs.getInt("ACCESS_RIGHT")
        val status = rs.getString("STATUS")
        val validFrom = DateUtil.dbDateFormat.parse(rs.getDate("VALID_FROM").toString())
        val validTill = DateUtil.dbDateFormat.parse(rs.getString("VALID_UNTIL").toString())
        val isSplitAllowed=rs.getBoolean("IS_SPLIT_ALLOWED") 
        val isAutoExpAllowed = (if(rs.getString("IS_AUTO_EXP_ALLOWED")=="1") true else false)
        val pushThrough = (if(rs.getString("PUSH_THROUGH")=="1") true else false)        
        val enty = AssortmentEntity(prjID, asstName, puar, asstType, accessRight,validFrom,validTill)
        enty.status_=(status)
        enty.isAutoExpAllowed_=(isAutoExpAllowed)
        enty.pushThrough =pushThrough
        enty.isSplitAllowed=isSplitAllowed
        asstEnty.append(enty)
      } //end of while
      if (rs != null) rs.close()
     asstEnty = getValidDSDAsstsForSA(asstEnty)
    } catch {
      case sqlE: SQLException => {
        log.error("Getting assortment failed for the parms" , sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting assortment failed for the parms" , e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try       
    asstEnty.toList
  } //end of getAssortmentEntity
  
  /*get valid DSD assortments for SA screen  */
  def getValidDSDAsstsForSA(userAssortments:ListBuffer[AssortmentEntity]): ListBuffer[AssortmentEntity] = {
    var assrts = new StringBuffer    
     userAssortments.filter(_.assortType == 4).map(_.projektID.toString).foreach(ele => {
        assrts.append(ele)
        assrts.append(",")
      })
      assrts = if(assrts.length()>0) assrts.deleteCharAt(assrts.length() - 1) else assrts
    
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    var validDSDassrtsForSa =ListBuffer[String]()
    
    try {
     if(assrts.length()>0) {
      pstmt = con.prepareStatement("""select distinct PROJEKT_XD_ID from ZB_BESTELLUNG where BESTELL_DAT=trunc(sysdate) and BESTELL_TYP= 'BBSU'and PROJEKT_XD_ID in (""" + assrts.toString() + """)""")
      var rs = pstmt.executeQuery()
      while(rs.next()) {
       validDSDassrtsForSa.+=:(rs.getInt("PROJEKT_XD_ID").toString())
      }
      if (rs != null) rs.close()
     userAssortments.filter(_.assortType == 4).foreach(ele =>{ 
      if(validDSDassrtsForSa.contains(ele.projektID.toString())) ele.isvalidDSDAsstrt =true
      else ele.isvalidDSDAsstrt =false
     })
    }
    } catch {
      case sqlE: SQLException => {
        log.error(" getValidDSDAsstsForSA is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getValidDSDAsstsForSA is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    userAssortments
  } //end of getValidDSDAsstsForSA
  
  /*To get Holidays List for next 180 days*/
  
  def getHolidaysList():ListBuffer[java.util.Date]={
    var con:Connection=null
    var pstmt:PreparedStatement=null
    var rs:ResultSet=null
    var holidayList=new ListBuffer[java.util.Date]()
    try{
      log.debug("select  feiertag  from rt_feiertage   where feiertag between trunc(sysdate) and trunc(sysdate+180)")
      
      con=RootApp.datasource.getConnection()
      pstmt = con.prepareStatement("select  feiertag  from rt_feiertage   where feiertag between trunc(sysdate) and trunc(sysdate+180)")
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        holidayList.+=(rs.getDate("feiertag"))
      }
    
      }
     catch {
      case sqlE: SQLException => {
        log.error("getMOQPercentage() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getMOQPercentage() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    holidayList
  }
  

  /*To get MOQ percentage on Assortment Level */
  def getMOQPercentage(assortments: List[AssortmentEntity]): HashMap[Long, Float] = {
    var con:Connection = null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var moqPerc = new HashMap[Long, Float]()  
    try {
       val projIds=assortments.map(_.projektID).mkString(",")
    
      con=RootApp.datasource.getConnection()
      pstmt = con.prepareStatement("select PROJEKT_XD_ID, MOQPERCENTAGE  from zb_projekte_xd where PROJEKT_XD_ID IN (" + projIds + ")")
       rs = pstmt.executeQuery()
      while (rs.next()) {
        var id = rs.getLong(1)
        var Percentage = rs.getFloat(2)
        moqPerc += (id -> Percentage)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getMOQPercentage() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getMOQPercentage() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    moqPerc
  }// getMOQPercentage
  /*To get MOQ percentage on Assortment Level */
  def getMOQPercentage4AutoExport(): HashMap[Long, Float] = {
    var con:Connection = null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var moqPerc = new HashMap[Long, Float]()  
    try {
      con=RootApp.datasource.getConnection()
      pstmt = con.prepareStatement("select PROJEKT_XD_ID, MOQPERCENTAGE  from zb_projekte_xd")
       rs = pstmt.executeQuery()
      while (rs.next()) {
        var id = rs.getLong(1)
        var Percentage = rs.getFloat(2)
        moqPerc += (id -> Percentage)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getMOQPercentage() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getMOQPercentage() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    moqPerc
  }// getMOQPercentage
  
  
   /*To get MOQ percentage on Assortment Level */
  def getSQSMap(assortments: List[AssortmentEntity]): HashMap[Long, (Float,Float,Float)] = {
    var con:Connection = null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var sqsTuple = new HashMap[Long, (Float,Float,Float)]()  
    try {
       val projIds=assortments.map(_.projektID).mkString(",")
       log.info("project id"+assortments)
      con=RootApp.datasource.getConnection()
      pstmt = con.prepareStatement("select PROJEKT_XD_ID ,sqsboxes,sqsdms,sqssb from zb_projekte_xd where PROJEKT_XD_ID IN (" + projIds + ")")
       rs = pstmt.executeQuery()
      while (rs.next()) {
        var id = rs.getLong(1)
        var sqsboxes = rs.getFloat("sqsboxes")
        var sqsdms =rs.getFloat("sqsdms")
        var sqssb =rs.getFloat("sqssb")
        
        sqsTuple += (id -> (sqsboxes,sqsdms,sqssb))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getSQSMap() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getSQSMap() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    sqsTuple
  }// getMOQPercentage

  
  
  
   def getDCHolidayMap(dcNos:String):HashMap[Int,(Int,Int,Int)]={ 
    var con:Connection = null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var dcHoliday = new HashMap[Int, (Int,Int,Int)]() 
    try {
      con=RootApp.datasource.getConnection()
      pstmt = con.prepareStatement("select lief_nr as dcNo,close_on_sat as sat,close_on_sun as sun,close_on_hol as holi from zb_laeger where lief_nr in (" + dcNos + ")")
       rs = pstmt.executeQuery()
      while (rs.next()) {
        var dcNo = rs.getInt(1)
        var sat = rs.getInt(2)
        var sun =rs.getInt(3)
        var holi =rs.getInt(4)
        dcHoliday += (dcNo -> (sat,sun,holi))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getDCHolidayMap() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getDCHolidayMap() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    dcHoliday
  }
  

  /*val messageQueryForentity="select id as id, priority as prio,sender as sentfrom,subject as headLine,message as Message from zb_notification_xd"
  
  def getEntities():List[RecieveMessageEntity]={  
    var con:Connection =null 
    var rs: ResultSet = null
    var pstmt:PreparedStatement=null
    var lbEntities = new ListBuffer[RecieveMessageEntity]()
    try{
      con = RootApp.datasource.getConnection() 
      pstmt=con.prepareStatement(messageQueryForentity)    
      rs=pstmt.executeQuery()   
      while(rs.next()){
         val oiGenEnty = RecieveMessageEntity(
          
        rs.getInt("id"),
           rs.getInt("prio"),
           rs.getString("sentfrom"),
           rs.getString("headLine"),
           rs.getString("Message")
            )
            lbEntities.append(oiGenEnty)     
      }     
    }catch {
      case e: Exception => {
     log.debug("sql exception"+e.printStackTrace())
      }
    } finally {     
      if (rs != null) rs.close()
      if(pstmt!=null)pstmt.close()  
      if (con != null) con.close()
    }
    
   
   var objfrom= new MessageJson()
  objfrom.list_=(json)
  
  val strst=gson.toJson(json)
  println(strst)
  val vt=gson.fromJson(strst,classOf[JsonMessageEntity])
lbEntities= lbEntities.map(ele=>{
   ele.Message=(convertToMessageString(ele.Message))
 ele})
 
    
 lbEntities.toList
}

  def convertToMessageString(json: String): String = {
    var gson = new Gson
    val vt = gson.fromJson(json, classOf[JsonMessageEntity])
    vt.message
  }
*/  /**
   * Get all users notification message count based on PUAR/BKZ*/
  def getNotificationMesgCount()={
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement =null
    var notificationMesgStCountList = ListBuffer[(Int, Int, Int)]()
    var notificationMesgCBCountList = ListBuffer[(Int, Int, Int)]()
    var notificationMesgStCountMap = Map[Int, Map[Int, Int]]()
    var notificationMesgCBCountMap = Map[Int, Map[Int, Int]]()
    try {
       pstmt= con.prepareStatement(storeNotificationMesgCountQry) 
       val stRs = pstmt.executeQuery()
       while(stRs.next){
          notificationMesgStCountList.+=((stRs.getInt("prio"),stRs.getInt("bkz"),stRs.getInt("cnt")))
       }
       
       pstmt= con.prepareStatement(cbNotificationMesgCountQry) 
       val cbRs = pstmt.executeQuery()
       while(cbRs.next){
          notificationMesgCBCountList.+=((cbRs.getInt("prio"),cbRs.getInt("puar"),cbRs.getInt("cnt")))
       }
      
       notificationMesgStCountMap = notificationMesgStCountList.groupBy(_._1).map(ele=> (ele._1, ele._2.groupBy(_._2).map(rec=> (rec._1, rec._2.head._3))))
       notificationMesgCBCountMap = notificationMesgCBCountList.groupBy(_._1).map(ele=> (ele._1, ele._2.groupBy(_._2).map(rec=> (rec._1, rec._2.head._3))))
     
      if(!con.getAutoCommit()) con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("exportProject() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("exportProject() operation is failed ")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    
    (notificationMesgStCountMap,notificationMesgCBCountMap)
   }
   
   def getSQSFutureOrderDays(): ListBuffer[Date] = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    val futureOrderDates = new ListBuffer[Date]()
    try {
       
      pstmt = con.prepareStatement(""" select order_date from(select distinct order_date from zb_t_liefertage where trunc(order_date)>trunc(sysdate) order by 1) where rownum = 1""") 
      rs = pstmt.executeQuery()
      while (rs.next) {
        futureOrderDates.append(DateUtil.toUtilDate(rs.getDate("order_date")))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("exportProject() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("exportProject() operation is failed ")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    futureOrderDates
  }

  /*To get store share for distribution key*/
  def getStoreShareValue(eksg: Int): Map[Int, Float] = {
    var con: Connection = null
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var shareValuesMap = Map[Int, Float]()
    try {
      con = RootApp.datasource.getConnection()
      pStmt = con.prepareStatement(storeShareValueQry)
      pStmt.setInt(1, eksg)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val hier_lfd = rs.getInt("hier_lfd")
        val shareValue = rs.getFloat("SHARE_VALUE")
        shareValuesMap += (hier_lfd -> shareValue)
      }
      //storeShareValueQry
    } catch {
      case sqlE: SQLException => {
        log.error("  getStoreShareValue()  failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" getStoreShareValue()  failed:", e)
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    shareValuesMap
  } // getStoreShareValue

  def getArtExchangeSearchType(puar: Int): (String, String) = {
    var con: Connection = null
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var searchTyp: String = ""
    var autoSearchTyp: String = ""
    try {
      con = RootApp.datasource.getConnection()
      pStmt = con.prepareStatement(artExchangeSearchTypQry)
      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        searchTyp = rs.getString("artexchange_search")
        autoSearchTyp = rs.getString("auto_artexchange_search")
        if (searchTyp.isEmpty() | searchTyp == null) searchTyp = RootAppConstants.DESC
        if ( autoSearchTyp == null ) autoSearchTyp = RootAppConstants.NO
        else if ( autoSearchTyp != null && autoSearchTyp.isEmpty()) autoSearchTyp = RootAppConstants.NO
      }
    } catch {
      case sqlE: SQLException => {
        log.error("  getArtExchangeSearchType()  failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" getArtExchangeSearchType()  failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
   (searchTyp, autoSearchTyp)
  }// end of getArtExchangeSearchType

def getStoreTours(eksg: Int): Map[Int, (Int,Int,Int,Int)] = {
    var con: Connection = null
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var storeToursMap = Map[Int, (Int,Int,Int,Int)]()
    try {
      con = RootApp.datasource.getConnection()
      pStmt = con.prepareStatement(storeTours)
      pStmt.setInt(1, eksg)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val hier_lfd = rs.getInt("hier_lfd")
       
        val t1 = rs.getInt("TOUR1")
        val t2 = rs.getInt("TOUR2")
        val t3 = rs.getInt("TOUR3")
        val t4 = rs.getInt("TOUR4")
        storeToursMap += (hier_lfd -> (t1,t2,t3,t4))
      }
      
    } catch {
      case sqlE: SQLException => {
        log.error("  getStoreTours()  failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" getStoreTours()  failed:", e)
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    storeToursMap
  } 

def getSplitAndexcludeTours(eksg:Int):ListBuffer[Boolean]={
  
    var con: Connection = null
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val tourList =  new ListBuffer[Boolean]()
    try {
      con = RootApp.datasource.getConnection()
      pStmt = con.prepareStatement(storeSpitQry)
      pStmt.setInt(1, eksg)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val flag = if(rs.getInt("isSpt")==1)true else false
       
        val t1 = if(rs.getInt("t1")==1)true else false
        val t2 = if(rs.getInt("t2")==1)true else false
        val t3 = if(rs.getInt("t3")==1)true else false
        val t4 = if(rs.getInt("t4")==1)true else false
        tourList+=(flag,t1,t2,t3,t4)
      }
      
    } catch {
      case sqlE: SQLException => {
        log.error("  getSplitAndexcludeTours()  failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" getSplitAndexcludeTours()  failed:", e)
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    tourList
  
}

 def getSelloutFilterEntity() = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result = ListBuffer[(Int, Int, Int ,Int , String, Int)]()
    var supNr: Int=0
    try {   
       pstmt = con.prepareStatement(getALLtypArticlesQuery)
     // pstmt.setDate(1,new java.sql.Date(new java.util.Date().getTime()))
      
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result.+=((rs.getInt(1),rs.getInt(2),rs.getInt(3),rs.getInt(4),rs.getDate(5).toString,rs.getInt(6)))
      }
      if(rs !=null) rs.close()
    
    }catch {
      case sqlE: SQLException => {
        log.error("getSelloutFilterEntity() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getSelloutFilterEntity() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of getMultiSupplierData
 
 // Function to request the token from IDAM
  def requestToken():  (String, Instant) = {
    val clientId = RootAppConstants.clientId_Movie
    val realmId = RootAppConstants.realmId_Movie
    val authHeader =  RootApp.getIdamMovieUrl._2
    val TokenURL =  RootApp.getIdamMovieUrl._1
    val client = HttpClients.createDefault()
    val post = new HttpPost(TokenURL)
    // Setting headers
    post.setHeader(new BasicHeader("Content-Type", "application/x-www-form-urlencoded"))
    post.setHeader(new BasicHeader("Authorization", authHeader))

    // Setting up the form parameters
    val params = List(
      new BasicNameValuePair("grant_type", "client_credentials"),
      new BasicNameValuePair("client_id", clientId),
      new BasicNameValuePair("realm_id", realmId)
    )

    // Attach the form parameters to the POST request
    post.setEntity(new UrlEncodedFormEntity(params.asJava))

    // Execute the request
    val response = client.execute(post)
    val entity = response.getEntity

    // Convert response entity to string
    val result = EntityUtils.toString(entity)

    // Close client resources
    client.close()
    // Parse the response to get the access token
    Try(new JSONObject(result)) match {
      case Success(json) => 
        val token = json.getString("access_token")
        val expiresIn = if (json.has("expires_in")) json.getInt("expires_in") else 3600 // default 1 hour
        val expiryTime = Instant.now().plusSeconds(expiresIn - 60) // refresh 1 min early
       (token, expiryTime)
      case Failure(ex) =>
        println(s"Error retrieving access token: ${ex.getMessage}")
        throw new RuntimeException("Failed to retrieve access token")
    }
  }



val storeNotificationMesgCountQry = """
   select prio,bkz,val,count(*) cnt from (
                      SELECT jt.*
  FROM zb_notification_xd m,
       json_table(message, '$'
         COLUMNS (
           prio VARCHAR2(32 CHAR) PATH '$.priority',
                      --ID VARCHAR2(32 CHAR) PATH '$.messageId',
        /*   NESTED                      PATH '$.puarList[*]'
             COLUMNS (puar VARCHAR2(32 CHAR) PATH '$.puar',
                      val  VARCHAR2(20 CHAR) PATH '$.value'),*/
                      
           NESTED                      PATH '$.storesList[*]'
             COLUMNS (bkz VARCHAR2(32 CHAR) PATH '$.sid',
                      val  VARCHAR2(20 CHAR) PATH '$.isread'
                      )                      
         )) AS "JT"
         where trunc(sysdate) between m.gueltig_ab and m.gueltig_bis
       )
                      where 1=1
                      and bkz is not null
                      and val = 'false'
                      group by prio,bkz,val--,id
                                            """

val cbNotificationMesgCountQry = """
                      select prio,puar,val,count(*) cnt from (
      SELECT jt.*
  FROM zb_notification_xd m,
       json_table(message, '$'
         COLUMNS (
           prio VARCHAR2(32 CHAR) PATH '$.priority',
                      --ID VARCHAR2(32 CHAR) PATH '$.messageId',
          NESTED                      PATH '$.puarList[*]'
             COLUMNS (puar VARCHAR2(32 CHAR) PATH '$.puar',
                      val  VARCHAR2(20 CHAR) PATH '$.isread')
                      
            /*NESTED                      PATH '$.storesList[*]'
             COLUMNS (bkz VARCHAR2(32 CHAR) PATH '$.bkz',
                      val  VARCHAR2(20 CHAR) PATH '$.value'
                      ) */                     
         )) AS "JT"
         where trunc(sysdate) between m.gueltig_ab and m.gueltig_bis
       )
                      where 1=1
                      and puar is not null
                      and val = 'false'
                      group by prio,puar,val--,id
                      """

val storeShareValueQry = """select hier_lfd, SHARE_VALUE 
                               from zb_store_pct_dist
                               where eksg=?
                               And SHARE_VALUE > 0"""

val artExchangeSearchTypQry = """
  select artexchange_search, auto_artexchange_search from zb_eksg_xd where eksg=?
  """
val storeTours = """SELECT distinct hier_lfd,TOUR1,TOUR2 , TOUR3 , TOUR4 
FROM ZB_STORE_TOUR where eksg=? and trunc(sysdate) between GUELTIG_AB and GUELTIG_BIS order by 1  """
val storeSpitQry="""SELECT SPT_DIST_KZ isSpt,store_tour1 t1,store_tour2 t2,store_tour3 t3,store_tour4 t4 FROM ZB_EKSG_XD where eksg=?"""

val getMultiSupplierQuery="""  SELECT DISTINCT
    
    m1.art_nr,
    m1.var,
    m1.gebi_nr,
    m1.lager_lief_nr dc_nr,
    m2.lief_nr,
    supplier_perc
FROM
    zb_multi_supplier         m1,
    zb_multi_supplier_details m2,
    zb_projektartikel_xd      part ,
    zb_projekte_xd p
WHERE
        m1.multi_supplier_id = m2.multi_supplier_id
    AND m1.art_nr = part.art_nr
    AND m1.var = part.var
    AND m1.gebi_nr = part.gebi_nr
    AND trunc(sysdate) BETWEEN part.gueltig_ab AND part.gueltig_bis
     AND trunc(sysdate) BETWEEN p.zeitr_von AND p.zeitr_bis
    AND p.projekt_xd_id=part.projekt_xd_id
    AND p.eksg_xd_id in (select eksg_xd_id from zb_eksg_xd where eksg= ?)
"""

private val assortmentAdminQuery = """
      select zpx.projekt_xd_id PROJEKT_XD_ID, zpx.projekt_name ASSORT_NAME, ze.eksg PUAR, zpx.kz_sortiment_typ ASSORT_TYPE, 2 ACCESS_RIGHT,zpx.status STATUS, zpx.zeitr_von VALID_FROM, zpx.zeitr_bis VALID_UNTIL, zpx.is_auto_exp_allowed, zpx.is_split_allowed,zpx.PUSH_THROUGH
      from zb_projekte_xd zpx, zb_eksg_xd ze where zpx.eksg_xd_id=ze.eksg_xd_id and zpx.status <> 'CLO'
      ORDER BY ze.eksg, upper(zpx.projekt_name)
      """

val getALLtypArticlesQuery = """ WITH Mado_sales AS (
    SELECT distinct sa.art_nr, sa.var, sa.vk_sku_gebi_nr, s.hier_lfd, s.liefer_dat, sa.gebi_nr
    FROM zb_bestellung s
    JOIN zb_bkz_verteilung sa 
    ON s.tid = sa.tid  
    WHERE s.bestell_dat >= trunc(sysdate)-15
    and vk_sku_gebi_nr is not null
    UNION
    SELECT DISTINCT
        b.art_nr,
        b.var,
        b.vk_sku_gebi_nr,
        a.hier_lfd,
        a.liefer_dat, 
        b.gebi_nr
    FROM zb_bestellung a
    JOIN zb_lief_bestellung b
    ON a.tid = b.tid
    WHERE trunc(a.bestell_dat) >= trunc(sysdate - 15)
    AND a.bestell_typ = 'DSD'
    AND a.projekt_xd_id IS NOT NULL
    AND a.eksg_xd_id IS NOT NULL
    AND b.vk_sku_gebi_nr IS NOT NULL
)
SELECT art_nr, var, vk_sku_gebi_nr, hier_lfd, liefer_dat,gebi_nr
FROM (
    SELECT art_nr, var, vk_sku_gebi_nr, hier_lfd, liefer_dat,gebi_nr,
           ROW_NUMBER() OVER (PARTITION BY art_nr, var, vk_sku_gebi_nr,hier_lfd ORDER BY liefer_dat DESC) AS rn
    FROM Mado_sales
)
WHERE rn = 1 """

val getDatesForMonthlysalesHistory =""" 
      SELECT 
    TO_CHAR(TRUNC(SYSDATE-1, 'YYYY'), 'YYYY')  AS current_year,
    TO_CHAR(TRUNC(SYSDATE-1, 'MM'), 'YYYYMM')  AS current_month,
    TO_CHAR(ADD_MONTHS(TRUNC(SYSDATE-1, 'MM'), -1), 'YYYYMM')  AS last_month,
    TO_CHAR(ADD_MONTHS(TRUNC(SYSDATE-1, 'MM'), -2), 'YYYYMM')  AS two_months_ago,
    TO_CHAR(ADD_MONTHS(TRUNC(SYSDATE-1, 'YYYY'), -12), 'YYYY')  AS last_year,
    TO_CHAR(ADD_MONTHS(TRUNC(SYSDATE-1, 'MM'), -11), 'YYYYMM')  AS eleven_months_ago,
    TO_CHAR(ADD_MONTHS(TRUNC(SYSDATE-1, 'MM'), -12), 'YYYYMM')  AS twelve_months_ago,
    TO_CHAR(ADD_MONTHS(TRUNC(SYSDATE-1, 'MM'), -13), 'YYYYMM')  AS thirteen_months_ago
FROM dual
  
  """

val getValuesForMonthlysalesHistory ="""  
  
    SELECT 
    SALES_THIS_YR,
    SALES_CURR_MON,
    SALES_LAST_MON,
    SALES_2_MON_AGO,
    SALES_LAST_YR,
    SALES_11_MON_AGO,
    SALES_12_MON_AGO,
    SALES_13_MON_AGO
  
FROM 
    zb_t_markt_sales
WHERE 
    TRUNC(trans_dat) = TRUNC(SYSDATE) - 1
    AND art_nr   = ?
    AND var      = ?
    AND gebi_nr  = ?
    AND hier_lfd = ?
    AND eksg_xd_id = ?
    
  """

}//end of RootAppGlue
