package net.metrosystems.ufm.orderimport;

object OIErrors extends Enumeration {
  val INV_PUAR_001 = "001"
  val INV_ASSART_002 = "002"
  val INV_ART_ORD_DATE_003 = "003"
  val INV_ART_DEL_DATE_004 = "004"
  val INV_SUPP_005 = "005"
  val INV_SID_006 = "006"
  val INV_ART_007 = "007"
  val INV_NIGHTRUN_ST_008 = "008"
  val SUPP_NOT_EXIST_FOR_BBXD_DEFAULT_009 = "009"
  val SUPP_EXIST_FOR_STAS_010 = "010"
  val PROJECT_ALREADY_EXPORTED_011 = "011"
  val INV_DC_012 = "012"
  val INV_ART_DC_013 = "013"
  val INV_PROCESS_TYPE_014 = "014"
  val SUPP_NOT_EXIST_FOR_OM_BBXD_RUSH_DEFAULT_015 = "015"
  val PRICE_MAINTAINED_INCONSISTENTLY_016= "016"
  val NEGITIVE_VALUE_017= "017"
  val INV_SID_018 = "018"
  val QUNATITY_ADJUSTED_INCONSISTENTLY_019= "019"
  /* Information Error codes will be start from 101 onwards */
  val INV_REM_STOC_101 = "101"
  /*Supplier assignment cannot be done as no history found*/
  val SUPPLIER_ASSIGN_NOT_NEED_102 = "102"
  val NO_HISTORY_DATA_103 = "103"
  val NO_SUPPLIER_FOUND_104 = "104"
  val OI_ERROR_DESC_PREFIX = "OI_ERROR_"
  val NO_DATA_FOUND ="404"  


  /*
   001	PUAR not valid
002	Assortment open for ordering
003	Invalid Article Order Date
004	Invalid Article Delivery Date
005	Invalid Supplier
006	Blocking code is not valid for commercial  supplier
007	Blocking code dc store  combination.
008	Invalid Store
010	Store is valid but distribution not prepared by "NIGHT RUN"
011	The project is already exported
012	Supplier  exist for STAS  Assortment

101	Not sufficient quantity
102 Supplier assignment can not be done as kz_auto_mengen_uebern is 0 
103 Supplier assignment cannot be done as no history data found
104 Supplier assignment cannot be done as no suppliers found
105 Insufficient Stock for distribution and Supplier assignment cannot be done as no suppliers found  
   */

}