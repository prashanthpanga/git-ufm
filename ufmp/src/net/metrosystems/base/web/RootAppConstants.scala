package net.metrosystems.base.web

import java.math.BigInteger

object RootAppConstants extends Enumeration {

  //In Memory Constants
  val ART_INFO = "ART_INFO"
  val ART_DC_STORE_INFO = "ART_DC_STORE_INFO"

  //Assortment types
  val BBXD = 0
  val BBXDAUTO = 1
  val STAS = 2

  //18.1.000 DSD via buyers Demand NEW ASSORTMENT TYPE's
  val BBXDDSD = 3
  val DSD = 4

  val NO_ASSORT_TYPE = -999
  
 // 18.2.000 Article Blocking in Store Quantity Screen 
  val Unblocked_Articles = "Irrelevant Articles"
  val Blocked_Articles = "Relevant Articles"
  val blockedListYES = "Yes"
  val blockedListNO ="No"  


  // Stock order modes
  val NEW_MODE = "NEW_MODE"
  val NOTIFY_MODE = "NOTIFY_MODE"
  val SEND_ORDER_MODE = "SEND_ORDER_MODE"
  val UPDATE_MODE_PRICE = "UPDATE_MODE_PRICE"
  val UPDATE_MODE_QUANTITY = "UPDATE_MODE_QUANTITY"
  //Handling of Article ADD/DELETE from  Order Maintenance
  val UPDATE_MODE_OM = "UPDATE_MODE_OM"
  val UPDATE_MODE_PRICE_QUANTITY = "UPD"
  val UPDATE_MODE_DAT = "DAT_UPD"

  //  PUAR user rights constants
  val PUAR_NO_ACCESS = 0
  val PUAR_READ_ACCESS = 1
  val PUAR_FULL_ACCESS = 2

  val STOC_DIST_TYP = "Stock Dist"
  val RUSH_TYP = "BBXD RUSH"
  val BBXD_TYP = "BBXD"

  val BBXD_DSD_TYP="BBXD-DSD"
 // val DSD_TYP="DSD"
  val PREORDER_TYP = "PREORDER"
  val PREORDERDISTRIBUTION_TYP = "PREORDERDISTRIBUTION"

  val STOCDIST_TYP = "STOCDIST"
    

  val PRED_TYP = "PRED"
  val STAS_TYP = "STAS"
  val STOC_TYP = "STOC"
  val SSSO_TYP = "SSSO"
  val STATUS_EXP = "EXP"
  val STATUS_CLO = "CLO"
  val STATUS_IWO = "IWO"
  val STATUS_IPE = "IPE"
  val STATUS_OPE = "OPE"
  val STATUS_INITIAL = "INITIAL"
  val STATUS_WWS="WWS"        
  val STATUS_DONE ="DONE"
  val STATUS_ERR ="ERR"
  val STATUS_TERMINATE = "TERMINATE"
  val STATUS_UPDATED ="UPDATED"
    
  val KZ_AKTIV = 1
  val STATUS_NEW = "NEW" // to be used in Store Quantities screen
  val BBST_TYP = "BBST"
  val BBSU_TYP = "BBSU"
  val RUSU_TYP = "RUSU"
  val RUST_TYP = "RUST"
  val FAX_STATUS = "OPEN"
  val STATUS_NOTIFIED = "NOTIFIED"
  val STATUS_NOTIFY = "NOTIFY"
  val STATUS_NOTIFY_ADD = "NOTIFY_ADD"
  val STATUS_NOTIFY_DEL = "NOTIFY_DEL"
  val STATUS_ORDERED = "ORDERED"
  val STATUS_RUN = "RUN"
  val STATUS_WAIT = "WAIT"
  val STATUS_FIN = "FIN"  
  val COT1 = 1  // cut of time 1 
  val COT2 = 2  // cut of time 2  
    
  val STATUS_DAT_UPD = "DAT_UPD" 
  val STATUS_PRE_DEL = "PRE_DEL"
  val STATUS_DEL = "DEL"
  val STATUS_PR_UPD = "PR_UPD"
  val STATUS_QU_UPD = "QU_UPD"
  val STATUS_PR_QU_UPD = "PR_QU_UPD"
  val STATUS_ADD = "ADD"
  val STATUS_GRE = "GRE"
  val STATUS_EPR = "EPR"
  val STATUS_UPD = "UPD"
  val STATUS_MLAND = "MLAND"
  val STATUS_ILAND = "ISLAND"  

  val ISLAND_TYP_UI="Split Group"
  val MLAND_TYP_UI="MAINLAND"    


  //Order Schema export types  
  val EXPORT_TYPE_NEW = 1
  val EXPORT_TYPE_EDIT = 2
  val EXPORT_TYPE_TERMINATE = 3
  val EXPORT_TYPE_DELETE = 4
  val EXPORT_TYPE_FORWARD = 7

  //DB Log constants
  val OS_SCHEDULE = "OS_SCHEDULE"
  val STORE_GROUP = "STORE_GROUP"
  val ARTICLE_ONLINE = "ARTICLE_ONLINE"

  val DB_LEVEL_INF = "I"
  val DB_LEVEL_WAR = "W"
  val DB_LEVEL_ERR = "E"

  /*Display Order type in UI*/
  val STOC_TYP_UI = "Stock Order"
  val STOC_DIST_TYP_UI = "Stock Distribution"
  val RUSH_TYP_UI = "BBXD-RUSH"
  val BBXD_TYP_UI = "BBXD"
  val SELF_SERVICE_STOCK_ORDER_UI = "Self Service Stock Order"
  val SELF_SERVICE_STOCK_ORDER_AND_STOC_DIST_UI = "Self Service SO & Stock Distribution"
  
    /*Display options for  Article Selection in OM Filter Panel*/ 
    val ONLY_ART = "Article lines only"
    val ONLY_ORD = "Order lines only"
    val ART_ORD = "All"
    
    /* VTO supplier Tab in General Parameters By default setting  while adding new supplier */
    val TRADINGTYPE = "VTO"
    val TRADINGFILETYPE = "V"

  //DSD status types
  val DSD_TYP = "DSD"
  val DSD_ORD_NEW = "NEW"
  val DSD_ORD_OPEN = "IWO"
  val DSD_ORD_NOTIFIED = "NOTIFIED"
  val DSD_ORD_ORDERED = "ORDERED"
  val DSD_ORD_EXPORTED = "EXP"
  val DSD_ORD_RUN="RUN"

 //Assortment status
  val NEW = "NEW"
  val OPEN = "OPE"
  val INWORK = "IWO"
  val CLOSED = "CLO"
  val IN_PREPARATION = "IPE"
  val NONE="NONE"

  //Assortment types with names
  val PRO_BBXD = "BBXD(default)"
  val PRO_BBXDAUTO = "BBXD with auto stock"
  val PRO_STAS = "Stock Assignment"
  //18.1.000 DSD via buyers Demand NEW ASSORTMENT TYPE's
  val PRO_BBXDDSD = "BBXD_DSD"
  val PRO_DSD = "DSD"

  val SC_BLOCKINGCODE = 1L
  val SC_BUBP = 2L
  val SC_BLOCKINGCODE_BUBP = 3L

  /**Export procedure has not exported db entry - 0*/
  val EXPORT_STATE_NOT_EXPORTED = 0
  /**Export procedure has exported db entry - 1*/
  val EXPORT_STATE_EXPORTED = 1
  /**Export procedure has exported db entry, and should be deleted - 2*/
  val EXPORT_STATE_DELETED = 2

  //Assortment Article status

  val TERMINATION_STATE_DELETED = 1
  val TERMINATION_STATE_TO_BE_DELETED = 2
  val TERMINATION_STATE_NOT_TERMINATED = 3
  val TERMINATION_STATE_ACTIVE_TOMORROW = 4

  val STYLE_DELETED = 1
  val STYLE_TO_BE_DELETED = 2
  val STYLE_ACTIVE_TOMORROW = 3
  val STYLE_NONE = 0
  
  val OPTION_YES = "J"
  val OPTION_NO = "N"  
  
  val MAX_CONNECTIONS = 40
  val MIN_CONNECTIONS = 10
  val IAS_FILE_DIR = "/oracle/projects/ias1013/ufmxd"
  val IAS_CONFIG = "iasconfig"
  val DS_CP_NAME = "UCP_UFM"
  val JBOSS_LOGPATH_BASEDIR = "/was/log/ocular/jboss-eap/3"
  val JBOSS_PATH = "/was/projects/jboss-eap/3"
  
 //Report statuses
  val STATUS_PENDING = "PENDING"
  val STATUS_RUNNING = "RUNNING"
  val STATUS_REPORT_DATA_FETCHED="DATA LOADED"
  val STATUS_FINISHED = "FINISHED"
  val STATUS_FAILED = "FAILED"
  val STATUS_DOWNLOADED = "DOWNLOADED"
  val STATUS_NONE = "NONE"

  //Report Mime Types
  val REPORT_EXCEL_MIMETYPE = "EXCEL"
  val REPORT_PDF_MIMETYPE = "PDF"

  val REPORT_EXCEL = ".xls"
  val REPORT_PDF = ".pdf"

  //Report constants
  val DEVIATION_LIST = "Deviation List"
  val PAXD_ORDER = "PAXD Order"
  val SOQ = "Supplier Order Quantity"

  //Report constants
  val PARAM_TMP_DIR = "TMP_DIR"
  val PARAM_USER_ALL = "ALL"
  val PARAM_STRUCTURE_ZB = "ZB"

  val REPORT_TYPE_DEVLIST = "DEVLIST"
  val REPORT_TYPE_PAXD = "PAXD"
  val REPORT_TYPE_SOQ = "SOQ"
  val REPORT_TYPE_NONE = "NONE"

  val REPORT_GEN_LOCATION = "C://Apps//Generated_Reports"

  val SUPPLIERS_ORDERED = 16
  val SUPPLIERS_NOTIFIED = 17
  val OPEN_ORDERS =18

  val ORDER_STATUS_NEW = "NEW"
  val ORDER_STATUS_NOTIFIED = "NOTIFIED"
  val ORDER_STATUS_ORDERED = "ORDERED"
  val ORDER_STATUS_EXP_TD = "EXP_TD"
  val ORDER_STATUS_EXP_MDLS = "EXP_MDLS"
  val ORDER_STATUS_EXP = "EXP"

  val REQ_COMMENT_TRUE = true
  val REQ_COMMENT_FALSE = false
  val NO_REPORT_DATA = "No data found for specified criteria"

  

  //oder types

  val PRE_TYP_UPDT = "STOCK_UPDT"
  val BBXD_TYP_UPDT = "BBXD_UPDT"
  val RUSH_TYP_UPDT = "RUSH_UPDT"

  //SC Constants
  val ORD_TYPE_BBXD_ORDER = 3
  val ORD_TYPE_RUSH_ORDER = 4
  val STAT_STORE_ORD_ART_NEW = "NEW"

  //Supplier communication   
  val PRE_ORDER_DOCUMENT = 1
  val BBXD_ORDER_DOCUMENT = 2
  val RUSH_ORDER_DOCUMENT = 3
  val DSD_ORDER_DOCUMENT = 4

  val PRE_ORDER_NOTIFY_DOCUMENT = 5
  val PRE_ORDER_NOTIFY_DOCUMENT_OM = 6
  val BBXD_ORDER_NOTIFY_DOCUMENT = 7
  val RUSH_ORDER_NOTIFY_DOCUMENT = 8
  val DSD_ORDER_NOTIFY_DOCUMENT = 9

  val PRE_ORDER_UPDATE_DOCUMENT = 10
  val BBXD_ORDER_UPDATE_DOCUMENT = 11
  val RUSH_ORDER_UPDATE_DOCUMENT = 12
  val PRE_ORDER_DISTRIBUTION_UPDATE_DOCUMENT = 13

  val QUANTITY_CHANGE_REPORT_DOCUMENT = 14

  val EMAIL = 1
  val FAX = 2

  val ORDER_TYPE_PRE_ORDER = 1
  val ORDER_TYPE_DSD_ORDER = 2
  val ORDER_TYPE_BBXD_ORDER =3
  val ORDER_TYPE_RUSH_ORDER = 4
  val ORDER_TYPE_PRE_ORDER_DISTR = 5
  val ORDER_TYPE_PRE_ORDER_UPDATE = 6
  val ORDER_TYPE_BBXD_ORDER_UPDATE = 7
  val ORDER_TYPE_RUSH_ORDER_UPDATE = 8
  val ORDER_TYPE_PRE_ORDER_DISTR_UPDATE = 9

  val ORDER_TYPE_BBXD_ORDER_STRING = "BBXD"
  val ORDER_TYPE_RUSH_ORDER_STRING = "RUSH"
  val ORDER_TYPE_PRE_ORDER_DISTR_STRING = "PRED"

  val ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS = "STOC"
  val ORDER_TYPE_BBXD_STORE_ORDER_STRING_UFMPLUS = "BBST"
  val ORDER_TYPE_BBXD_SUPPLIER_ORDER_STRING_UFMPLUS = "BBSU"
  val ORDER_TYPE_RUSH_STORE_ORDER_STRING_UFMPLUS = "RUST"
  val ORDER_TYPE_RUSH_SUPPLIER_ORDER_STRING_UFMPLUS = "RUSU"
  val ORDER_TYPE_DSD_ORDER_STRING_UFMPLUS = "DSD"
  val ORDER_TYPE_STOCK_ASSIGN_STRING_UFMPLUS = "STAS"
  val STATUS_BBXD_OR_RUSH_ORDER_ART_UPD_EXPORTED = "EXP"
  val MESSAGE_TYPE_EMAIL = "EMAIL"
  val MESSAGE_TYPE_AUTOEXPORTEMAIL = "AUTO_EXPORT_EMAIL"
  val MESSAGE_TYPE_AUTOEXPORT="AUTO_EXPORT"    
  val MESSAGE_TYPE_FAX = "FAX"
  val MESSAGE_TYPE_EDI_EXPORT = "EDI_EXP"
  val MESSAGE_TYPE_VTO_EXPORT = "TO_EXP"
  val MESSAGE_TYPE_VTO_WS_EXPORT = "VTO_SERVICE"
    
  val SUPPLIER_ASSIGNMENT_VIEW = "SUPPLIER_ASSIGNMENT_VIEW"
  val PRE_ORDER_VIEW = "PRE_ORDER_VIEW"
  val DSD_ORDER_VIEW = "DSD_ORDER_VIEW"
  val DSD_ORDER_NEW_VIEW = "DSD_ORDER_NEW_VIEW"
  val ORDER_MAINTENANCE = "ORDER_MAINTENANCE"
  val FILE_UPLOAD_RUSH_ORDER = "FILE_UPLOAD_RUSH_ORDER"
  val FILE_UPLOAD_STOC_ORDER = "FILE_UPLOAD_STOC_ORDER"
  val FILE_UPLOAD_DSD_ORDER ="FILE_UPLOAD_DSD_ORDER"
  val REPORT_SCREEN_VIEW = "REPORT_SCREEN_VIEW"
  val ORDER_HELPER_VIEW = "ORDER_HELPER_VIEW"
  val SUPPLIER_COMMUNICATION_VIEW = "SUPPLIER_COMMUNICATION_VIEW"
  val FILEUPLOAD_SCREEN_VIEW = "FILEUPLOAD_SCREEN_VIEW"

  val STATUS_DSD_ORDER_ORDERED = "ORDERED"
  val STATUS_DSD_ORDER_NOTIFIED = "NOTIFIED"
  val STATUS_DSD_ORDER_EXPORTED = "EXP"

  val STATUS_PRE_ORDER_NEW = "NEW"
  val STATUS_PRE_ORDER_NOTIFIED = "NOT"
  val STATUS_PRE_ORDER_EXPORTED = "EXP"
  val STATUS_PRE_ORDER_PRE_DEL_UPDATED = "PRE_DEL"
  val STATUS_PRE_ORDER_ART_ADD_UPDATED = "ADD"
  val STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED = "PRE_DEL"
  val STATUS_PRE_ORDER_ART_CLOSED = "CLO"
  val STATUS_PRE_ORDER_ART_PRICE_UPDATED = "PR_UPD"
  val STATUS_PRE_ORDER_ART_QUANTITY_UPDATED = "QU_UPD"
  val STATUS_PRE_ORDER_ART_UPD_EXPORTED = "EXP"
  val STATUS_PRE_ORDER_OM_UPD = "UPD"

  val STATUS_ORDER_NEW = "NEW"
  val STATUS_ORDER_NOTIFIED = "NOTIFIED"
  val STATUS_ORDER_ORDERED = "ORDERED"
  val STATUS_ORDER_EXP = "EXP"
  val STATUS_ORDER_EXP_TD = "EXP_TD"
  val STATUS_ORDER_EXP_MDLS = "EXP_MDLS"

  val STATUS_BBXD_OR_RUSH_ORDER_ART_PRICE_UPDATED = "PR_UPD"
  val STATUS_BBXD_OR_RUSH_ORDER_ART_QUANTITY_UPDATED = "QU_UPD"

  val STATUS_STORE_ORDER_ARTICLE_NEW = "NEW"
  val STATUS_STORE_ORDER_PRE_ORDER_QUANTITY_UPDATED = "UPD"
  val STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED = "EPR"
  val STATUS_STORE_ORDER_PRE_ORDER_EXPORTED = "EXP"
  val STATUS_STORE_ORDER_PRE_ORDER_EXPORT_PREPARED = "EPR"

  val STATUS_ORDER_ORDERED_BY_EMAIL = 1
  val STATUS_ORDER_ORDERED_BY_FAX = 2
  val STATUS_ORDER_ORDERED_BY_PDF = 4
  val STATUS_ORDER_ORDERED_BY_EDI =  8

  val EXPORTCONTROL_STATUS_STARTED =  2
  val EXPORTCONTROL_STATUS_ENDED =  3
  val EXPORTCONTROL_STATUS_ERRO =  4
  val STOCK_ORDER_NEW = "STOCK_ORDER_NEW"
  val STOCK_ASSIGNMENT_REDIRECT="STOCK_ASSIGNMENT_REDIRECT"
  val EDI_EXPORT_DONE = "EDI_Export_Done_Msg"
  val VTO_EXPORT_DONE = "VTO_Export_Done_Msg"

  val PRIORITY_ERROR = "E"
  val PRIORITY_INFO = "I"

  val PAR_EXPORT_OM_SD = "EXPORT_OM_SD"
  val PAR_EXPORT_OM_SO = "EXPORT_OM_SO"
  val PAR_EXPORT_OM_BBXD = "EXPORT_OM_BBXD"

  val FAX_STATUS_OPEN = "OPEN"
  val FAX_STATUS_FAXED = "FAXED"
  val FAX_STATUS_ERROR = "ERROR"

  val PAR_TIMEZONE_COUNTRY = "TIMEZONE_COUNTRY"

  val OM_ORDER_VIEW_BBXD = "OM_ORDER_VIEW_BBXD"
  val OM_ORDER_VIEW_RUSH = "OM_ORDER_VIEW_RUSH"
  val OM_ORDER_VIEW_PREDISTRIBUTION = "OM_ORDER_VIEW_PREDISTRIBUTION"
  val OM_ORDER_VIEW_PREORDER = "OM_ORDER_VIEW_PREORDER"

  val DD_MM_YYYY = "dd.MM.yyyy"
  val DD_MM_YYYY_HH_MM = "dd.MM.yyyy HH:mm"

  val DOC_HOLDR_TYP_PDF = "application/pdf"

  val EXPORTCONTROL_STATUS_PREPARED = 1
  val IF_PRICEUPDATE = 7 // EGT72374
  val IF_153_STOREORDER_BBXD = 1
  val IF_105_MDLSORDER_BBXD = 4
  val IF_153_STOREORDER_RUSH = 8
  val IF_105_MDLSORDER_RUSH = 9
  val IF_105_MDLSORDER_PRED = 10
  val IF_153_STOREORDER_PRED = 11
  val IF_153_STOREORDER_BBXD_DSD = 20

  val PAR_LOCAL_TMP_DIR = "LOCAL_TMP_DIR"
  val PAR_FTP_PW_EDI = "FTP_SRV_PW"
  val UNIX_FILE_SEPARATOR = "/"
  
  //Number of decimal places for quantity fields in UFM
  //This constant is used for multiplying reasons when using modulo (e.g. during calculation of MOQ!) 
  //so that one can use whole numbers during modulo and thus get a correct result. 
  //e.g.: 
  // 2166f % 5.7f will result in 7.247925E-5 (due to limited calculation precision of floats!)
  // but 216600 % 570 will result in correct 0.0
  //As the database fields are designed as 11,2 the constant will be set to 2
  //MOQ is defined as 7,1 therefore it is also enough for MOQ. 
  val NUMBER_OF_DECIMAL_PLACES_IN_UFM = 2
  // as number of decimal places will never be very high, a float is enough
  val DECIMAL_PLACES_MULTIPLIER = math.pow(10, NUMBER_OF_DECIMAL_PLACES_IN_UFM).toFloat
  
  // CUT_OFF_TIMES
  val CUT_OFF_TIME_1 = 1
  val CUT_OFF_TIME_2 = 2

  val ARTICLE = "ARTICLE"
  val DC = "DC"
  val STORE = "STORE"
    
  //SA Constants
  val DSD_ORD_UPDATED = "UPDATED"
  val DSD_ORD_CREATED = "CREATED"
  val EXPORTCONTROL_STATUS_WAITING = 6
  
  val SPLIT_BASIC = "Split Basic"
  
      //Login Page constants
  val ACC_STATUS_EXPIRED = "EXPIRED"
  val LOGON_STATUS_NEW = "NEW"
  val LOGON_STATUS_OK = "OK"
  val LOGON_STATUS_EXPIRED = "EXPIRED"
  val LOGON_STATUS_WRONGPWD = "WRONGPWD"
  val LOGON_STATUS_LOCKED = "ACCOUNTLOCKED"
  val LOGON_STATUS_UNKNOWN = "UNKNOWN"
  val LOGONERROR_PASSWORD_EXPIRED = "logonerrormessages.password_expired"
  val LOGONERROR_WRONG_PASSWORD = "logonerrormessages.wrong_password"
  val LOGONERROR_ACCOUNT_LOCKED = "logonerrormessages.account_locked"
  val LOGONERROR_UNKNOWN_ERROR = "logonerrormessages.unknown_error"
  val ENCRYPT_TYPE_LOGON = "LOGON"
  val ENCRYPT_TYPE_NORMAL = "NORMAL"
  val EXCEPTION_ORA_01017 = "01017" // Wrong User/Password
  val EXCEPTION_ORA_28000 = "28000" // Acoount locked
  val EXCEPTION_ORA_28001 = "28001" // Password expired
  val USER_ROLE_ADMIN = "ADMIN"
  val USER_ROLE_STORE = "BKZ"
  val USER_ROLE_SUPPLYCHAIN = "SC"
  
  val USER_NOT_FOUND = "logon_error_long"
  val TYPE_FILE_UPLOAD ="FILE_UPLOAD"
  val USER_FILE_UPLOAD ="FU_"   
 val MDLS_PHY_TYP = "MDLS_PHY" //STOC
 val MDLS_WA_TYP = "MDLS-WA" //DIST
 val MDLS_WE_TYP  = "MDLS-WE" //STOC
 val MDLS_BV_TYP = "MDLS_BV" //STOC
    
   //Handling of status of Order/Article  for VTO suppliers
  val VTO_SEND_ORDER_MODE = "01"
  val VTO_UPDATE_MODE_PRICE_QUANTITY = "02"
  val VTO_UPDATE_MODE_DAT = "03"
  val VTO_UPDATE_MODE_OM = "04"
    
  val VTO_STATUS_QU_UPD = "14"
  val VTO_STATUS_PR_UPD = "07"  
  val VTO_STATUS_PR_QU_UPD = "18"
  val VTO_STATUS_ADD = "15"
  val VTO_STATUS_DEL = "16"
  val VTO_SUPP_TYPE="VTO"
  val FTP_SRV_VTO_PW = "986hbFjha!aa0961aj."
  
  // This constant  is used to save the admin row preferences with UFMADMIN as user ID
  val UFMADMIN = "UFMADMIN"

  val STANDARD_SALES = "STANDARD_SALES"
  val PROMOTION_SALES="PROMOTION_SALES"
  val SELL_OUT_SALES = "SELL_OUT_SALES"
  val MON_SELL_OUT_SALES = "MON_SELL_OUT_SALES"
  val DEPO_TRANSFER_SALES = "DEPO_TRANSFER_SALES"
  
  //promotions for StoreQuantity's
    
  val ON_Promotion="On Promo "
  val NOT_ON_Promotion="Not on promo "
  val ADMIN_USER = 1
  val ONLY_CB_USER=2
  val ONLY_STORE_USER=3
   val BUBP ="BUBP"
   val NBP="NBP"
   val NNBP="NNBP"

   val DESC = "DESC"
   val SG = "SGNR"
   val NO = "NO"
   val ART_NO = "ARTNR"
   
   val ASSCD= "ASSCD"
   val ACL = "ACL"
   
//Logger Default Constants
  val TRANS_BEGIN = "TranBegin"
  val TRANS_END = "TranEnd"
  val USER_ID="System"
  val SESSION_ID="System"
  val REQUEST_ID= "11111"
  val TRANS_ST="#"
  val OS="OS"
  val FIXED="FIXED"
  //preOrdering
    val PREPARE="PREP"
    val PUBLISH="PUB"
    val SELECT="SELECT"
    val ARTSELECT="ARTSELECT"
    val EXPIRECAP="EXPIRECAP"

    
   val PREORDER_Del_DAY_DC=  "DelDayDc"
  val PREORDER_DEL_DAY_STORE = "DelDayStore"
  val PREORDER_SALES_DAY = "SalesDay"
   val MESSAGE_TYPE_PREORDER="PRE_ORDER_EXPORT"
   val PREORDER = "PRE_ORDER"
   val PUSHTHROUGH = "PUSH_THROUGH"
   
   val PREORDERSALESOPEN = "SAP-OPE"
   val PREORDERSALESCLOSE = "SAP-CLO"
   val PREORDERCAPTUREOPEN = "CAP-OPE"
   val PREORDERCAPTURECLOSE = "CAP-CLO"
   
   //UFM-531 supplier Exchange for OMSO
   val SEND_ORDER_MODE_OM= "SEND_ORDER_MODE_OM"
   val STATUS_PRE_EXP = "PRE_EXP"
   
//WS call
   val WS_BAD_REQUEST="Requested URL is not valid, please check"
   val WS_NO_CONSUME_EXPORT="Order exists, but it is neither consumed by web serice nor exported."
   val WS_ORDER_NEW="Order exists, but it is not yet exported."
   val WS_ORDER_DEL="Order exists, but it was in delete status."
   val WS_HISTORY_ORD="It is a Historic Order"
   val WS_NOT_VTO_SUPP="Order doesn't belongs to VTO supplier."
   val WS_ORD_NOT_EXIST="Order number doesn't exist."
 
   val MANDATORY= "Mandatory"
   val N0N_MANDATORY=   "Non-Mandatory"
   
   //WS call supplier exchange
   val WS_STATUS_SUCCESS="OK"
   val WS_STATUS_FAIL="NOK"
   val NEW_ORDER="New order created successfully and the order no is: "
   val WS_SOURCE_SUP_NOT_TO_TYP ="The source supplier is not a TO type."
   val WS_TARGET_SUP_NOT_TO_TYP="The target supplier is not a TO type."
   val ws_SOURCE_TARGET_SUP_NOT_SAME="The source and target suppliers should be different"
   val WS_TARGET_SUPPLIER="The target supplier has no relation with this article in master data."
   val WS_ORDER_POSITION_INVALID="Requested Order positon is not valid because of invalid status for exchange the supplier."
   val VALIDATING_ORD_POSITION_FAILED="Validating order position failed due to."
   val ORDER_POSITION_INFO_FAILED="Order position info failed due to."
   val SUPPLIER_FAILED="Getting the supplier in the given combination order position failed due to."
   val CREATE_STOCK_ORD_FAILED="New stock order creation failed due to."
   val ORD_POSITION_INS_UPD_FAILED="New order position insert/update failed due to."
   val ORD_POSITION_IS_EXIST_FAILED="Is order position exist failed due to."
   val UPDATING_NEW_ORDNO_FAILED="Updating the new order to the existing position failed due to."
   val ORD_POSITION_DATA_FAILED="Getting order position related failed due to."
   val ORD_DISTRIBUTION_INFO_FAILED="Getting order distribution information failed due to."
   val NEW_ORD_DISTRIBUTIONS_FAILED="Insertion of new order distribution failed due to."
   val ORD_DISTRIBUTION_ZERO_FAILED="Order distributions set back to zero failed due to."
   val ORD_POSITION_STATUS_UPD_FAILED="DEL status upd failed in order position due to."
   val CHECK_POSTION_DEL_FAILED="Order postion deledted under the order is failed due to."
   val DELETE_ORD_POSTION="Delete the order failed due to."
   val DELETE_ORD_STATUS_UPD_FAILED="Export process failed due to."
   val NEW_ORD_STATUS_UPD_FAILED ="EXP status update failed for order due to."
   val NEW_ORD_POSITION_STATUS_UPD_FAILED = "WWS status upate failed for order position due to"
   
   //Delivery date update in WS
   val WS_WRONG_INPUT = "The given input data is wrong."
   val WS_SUP_NOT_TO_TYP = "The supplier which is related to this order is not a TO type."
   val WS_ORDER_INVALID ="The given order number is not eligible for delivery date update, possible reason could be invalid status of order/position"
   val WS_INPUT_NOT_VALID="Given input details are not valid for processing"
   val WS_PRE_ORDER_STATUS_UPD_FAILED = "preorder status update failed."
   val WS_DELIVERY_DATE_WRONG_FORMAT = "The given delivery date is not a correct format. Expected format is dd.MM.yyyy"
   val WS_LINKED_ORDERS_FAILED = "Failed to get linked orders."
   val WS_DEL_DATE_UPD_FAILED = "Delivery update failed."
   val WS_DEL_DATE_USER = "WS_DEL_UPD"
   val WS_UPD_DIST_FAILED="Update distribution failed"
   val WS_FAILED_SET_BACK = "Failed set back stock."
   val WS_DEL_DAY_UPD_SUCCESSFULLY="Delivery date updated successfully."
   val WS_DEL_UPD_FAILED_FOR_DIST = "Delivery date update failed for stoc distributions"
   val WS_DEL_DAY_DIFFERENT="Current delivery date and updated delivery date should be different"
   val WS_DIST_INFO_FAILED = "Failed to get distribution info"
   val WS_GIVEN_DATE_VALIDATION_FAILED="Failed to validate the given date."
   val WS_ORD_INFO_FAILED="Failed to get order information."
   val WS_NEW_DIST_INFO_FAILED="Failed to get the distributions which are in new status."
   val WS_GIVEN_DATE="Given date should be equal or greater than the current date."
   val WS_NEW_BBXDRUSH_ORD="New BBXD/RUSH order creation failed."
   val WS_PRED_ORD_EXPORT_FAILED="Export of pred orders failed."
   val WS_STAS_ORD_EXPORT_FAILED="Export of stas orders failed."
   val WS_GIVEN_DATE_IS_SAT="Given date is Saturday, platform is closed on Saturday therefore delday update is not possible."
   val WS_GIVEN_DATE_IS_SUN="Given date is Sunday, platform is closed on Sunday therefore delday update is not possible."
   val WS_GIVEN_DATE_IS_HOLIDAY="Given date is holiday, platform is closed on holiday therefore delday update is not possible."
   
   val IDAM_Endpoint_PP="https://idam-pp.metrosystems.net/authorize/api/oauth2/introspect"
   val IDAM_Endpoint_P="https://idam.metrosystems.net/authorize/api/oauth2/introspect"
   val IDAM_AUTH_PP="Basic VUZNX01BTkFHRVI6VXJZOEVhcHFIRA=="
   val IDAM_AUTH_P="Basic VUZNX01BTkFHRVI6Wk5XOEZNeFlGcg=="
   val IDAM_Endpoint_Movie_PP="https://idam-pp.metrosystems.net/authorize/api/oauth2/access_token"
   val IDAM_Endpoint_Movie_P="https://idam.metrosystems.net/authorize/api/oauth2/access_token"
   val IDAM_AUTH_Movie_PP="Basic VUZNX0RBVEFfSU1QT1JUOldhcGs3SzJ6Umg="
   val IDAM_AUTH_Movie_P="Basic VUZNX0RBVEFfSU1QT1JUOms1MVlyUXNZaXg=" 
   val clientId_Movie = "UFM_DATA_IMPORT"
   val realmId_Movie = "MOVIE_RLM"
   val WS_GIVEN_DATES_LIMIT_EXCEED = "Given from date is older than 30 days."
   val WS_GIVEN_FROM_TO_DATES ="Given from & to dates should be fall on the same date."
   val INVALID_REQUEST = "Not a valid request. Missing input parameters fromDate/toDate."
   val FROMDATE_BEFORE_TODATE = "From date should be before the to date."
   
   //ws call for obc
   val OBCWS_QTY_UPD_SUCCESSFULLY="Wish Qty updated successfully."
   val OBCWS_NO_ARTICLES_UPDATED ="No Articles to update Qty."
   val OBCUrl_DEV = "http://farm01-ufm-dev.was.metro.info:20100/ufm/"
   val OBCUrl_QA = "http://farm01-ufm-qa.was.metro.info:20100/ufm/"
   val OBCUrl_PP = "http://farmoci01-ufm-pp.oci.metro.info:20100/ufm/"
   val OBCUrl_P ="http://farmoci01-ufm.oci.metro.info:20100/ufm/"
   val OBCWS_SALESINFO_UPD_SUCCESSFULLY="Sales information updated successfully."
   val OBCWS_SALESINFO_NO_ARTICLES_UPDATED ="No Articles to update Sales Information."
   val OBCWS_NO_ARTICLES_MATCHED_FINALUPDATE ="No Articles matched with target country in the final update"
   val OBCWS_ARTICLES_MATCHED_FINALUPDATE ="Articles matched with target country in the final update"
   val FUSERVICE = "FUSERVICE"
    
}
