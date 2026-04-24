/**
 * 
 */
package de.mgi.mms.ufm2.reporting.core;


import java.math.BigInteger;


/**Constants 
 * 
 * 
 * @author xgxthka
 *
 */
public interface Constants {
	
  //constants used for communication
    public static final Integer PRE_ORDER_DOCUMENT = Integer.valueOf("1");
    public static final Integer BBXD_ORDER_DOCUMENT = Integer.valueOf("2");
    public static final Integer RUSH_ORDER_DOCUMENT = Integer.valueOf("3");
    public static final Integer DSD_ORDER_DOCUMENT = Integer.valueOf("4");
    public static final Integer ORDER_STATUS_DOCUMENT = Integer.valueOf("15");
    
    
	public static final Integer MAX_TABLE_ROW_COUNT = new Integer("20");
	/**Export procedure has not exported db entry - 0*/
	public static final BigInteger EXPORT_STATE_NOT_EXPORTED = new BigInteger("0");
	/**Export procedure has exported db entry - 1*/
	public static final BigInteger EXPORT_STATE_EXPORTED = new BigInteger("1");
	/**Export procedure has exported db entry, and should be deleted - 2*/
	public static final BigInteger EXPORT_STATE_DELETED = new BigInteger("2");
	//ReportCreation
	public static final String SOQ = "SOQ";
    public static final String DEVLIST = "DEVLIST";
    public static final String PAXD = "PAXD";
    
    public static final String DD_MM_YYYY = "dd.MM.yyyy";
    public static final String DD_MM_YYYY_HH_MM = "dd.MM.yyyy HH:mm";
    public static final String HH_MM_SS = "HH:mm:ss";
    
    // Format styles f. Excel
    public static final String REPORT_STYLE_NORMAL = "NORMAL";
    public static final String REPORT_STYLE_NUMBER = "NUMBER";
	public static final String REPORT_STYLE_BOLDER_TABLE = "REPORT_STYLE_BOLDER_TABLE";
	public static final String REPORT_STYLE_BOLDER_COL_HEADER = "REPORT_STYLE_BOLDER_COL_HEADER";
	public static final String REPORT_STYLE_NORMAL_HEADER = "REPORT_STYLE_NORMAL_HEADER";
	public static final String REPORT_STYLE_BOLDER_HEADER = "REPORT_STYLE_BOLDER_HEADER";
	public static final String REPORT_STYLE_BIGGER_HEADER = "REPORT_STYLE_BIGGER_HEADER";
    
}