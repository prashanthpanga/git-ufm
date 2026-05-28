package net.metrosystems.ufm.common.webservice;

import javax.xml.bind.annotation.XmlType;



@XmlType(propOrder={"LAGER_LIEF_NR","ILN_NR","LIEF_NR","MATCH_NAME","LIEFER_DAT","BESTELL_NR","ART_NR","ART_BEZ","VAR","BBN","SUBSYS_ART_NR","ARTICLE_CATEGORY_NUMBER","BUYING_BDL_EAN","SELLING_BDL_EAN","BEST_MENGE","BOX","BAS_PRICE_CONTENT","BAS_PRICE_CONT_MEASURE_UNIT","COUNTRY_OF_ORIG","FLOW_TYPE"})
public class Order {

	private int LAGER_LIEF_NR;
	private String ILN_NR;
	private int LIEF_NR;
	private String MATCH_NAME;
	private String LIEFER_DAT;
	private Long BESTELL_NR;
	private int ART_NR;
	private String ART_BEZ;
	private int VAR;
	private int BBN;
	private int SUBSYS_ART_NR;
	private Long ARTICLE_CATEGORY_NUMBER;
	private String BUYING_BDL_EAN;
	private String SELLING_BDL_EAN;
	private Float BEST_MENGE;
	private Float BOX;
	private Float BAS_PRICE_CONTENT;
	private String BAS_PRICE_CONT_MEASURE_UNIT;
	private String COUNTRY_OF_ORIG;
	private String FLOW_TYPE;

	public Order() {
		super();
		// TODO Auto-generated constructor stub
	}

	public Order(int lAGER_LIEF_NR, String iLN_NR, int lIEF_NR,
			String mATCH_NAME, String lIEFER_DAT, Long bESTELL_NR, int aRT_NR,
			String aRT_BEZ, int vAR, int bBN, int sUBSYS_ART_NR,
			Long aRTICLE_CATEGORY_NUMBER, String bUYING_BDL_EAN,
			String sELLING_BDL_EAN, Float bEST_MENGE, Float bOX,
			Float bAS_PRICE_CONTENT, String bAS_PRICE_CONT_MEASURE_UNIT,
			String cOUNTRY_OF_ORIG, String fLOW_TYPE) {
		super();
		LAGER_LIEF_NR = lAGER_LIEF_NR;
		ILN_NR = iLN_NR;
		LIEF_NR = lIEF_NR;
		MATCH_NAME = mATCH_NAME;
		LIEFER_DAT = lIEFER_DAT;
		BESTELL_NR = bESTELL_NR;
		ART_NR = aRT_NR;
		ART_BEZ = aRT_BEZ;
		VAR = vAR;
		BBN = bBN;
		SUBSYS_ART_NR = sUBSYS_ART_NR;
		ARTICLE_CATEGORY_NUMBER = aRTICLE_CATEGORY_NUMBER;
		BUYING_BDL_EAN = bUYING_BDL_EAN;
		SELLING_BDL_EAN = sELLING_BDL_EAN;
		BEST_MENGE = bEST_MENGE;
		BOX = bOX;
		BAS_PRICE_CONTENT = bAS_PRICE_CONTENT;
		BAS_PRICE_CONT_MEASURE_UNIT = bAS_PRICE_CONT_MEASURE_UNIT;
		COUNTRY_OF_ORIG = cOUNTRY_OF_ORIG;
		FLOW_TYPE = fLOW_TYPE;
	}

	public int getLAGER_LIEF_NR() {
		return LAGER_LIEF_NR;
	}

	public void setLAGER_LIEF_NR(int lAGER_LIEF_NR) {
		LAGER_LIEF_NR = lAGER_LIEF_NR;
	}

	public String getILN_NR() {
		return ILN_NR;
	}

	public void setILN_NR(String iLN_NR) {
		ILN_NR = iLN_NR;
	}

	public int getLIEF_NR() {
		return LIEF_NR;
	}

	public void setLIEF_NR(int lIEF_NR) {
		LIEF_NR = lIEF_NR;
	}

	public String getMATCH_NAME() {
		return MATCH_NAME;
	}

	public void setMATCH_NAME(String mATCH_NAME) {
		MATCH_NAME = mATCH_NAME;
	}

	public String getLIEFER_DAT() {
		return LIEFER_DAT;
	}

	public void setLIEFER_DAT(String lIEFER_DAT) {
		LIEFER_DAT = lIEFER_DAT;
	}

	public Long getBESTELL_NR() {
		return BESTELL_NR;
	}

	public void setBESTELL_NR(Long bESTELL_NR) {
		BESTELL_NR = bESTELL_NR;
	}

	public int getART_NR() {
		return ART_NR;
	}

	public void setART_NR(int aRT_NR) {
		ART_NR = aRT_NR;
	}

	public String getART_BEZ() {
		return ART_BEZ;
	}

	public void setART_BEZ(String aRT_BEZ) {
		ART_BEZ = aRT_BEZ;
	}

	public int getVAR() {
		return VAR;
	}

	public void setVAR(int vAR) {
		VAR = vAR;
	}

	public int getBBN() {
		return BBN;
	}

	public void setBBN(int bBN) {
		BBN = bBN;
	}

	public int getSUBSYS_ART_NR() {
		return SUBSYS_ART_NR;
	}

	public void setSUBSYS_ART_NR(int sUBSYS_ART_NR) {
		SUBSYS_ART_NR = sUBSYS_ART_NR;
	}

	public Long getARTICLE_CATEGORY_NUMBER() {
		return ARTICLE_CATEGORY_NUMBER;
	}

	public void setARTICLE_CATEGORY_NUMBER(Long aRTICLE_CATEGORY_NUMBER) {
		ARTICLE_CATEGORY_NUMBER = aRTICLE_CATEGORY_NUMBER;
	}

	public String getBUYING_BDL_EAN() {
		return BUYING_BDL_EAN;
	}

	public void setBUYING_BDL_EAN(String bUYING_BDL_EAN) {
		BUYING_BDL_EAN = bUYING_BDL_EAN;
	}

	public String getSELLING_BDL_EAN() {
		return SELLING_BDL_EAN;
	}

	public void setSELLING_BDL_EAN(String sELLING_BDL_EAN) {
		SELLING_BDL_EAN = sELLING_BDL_EAN;
	}

	public Float getBEST_MENGE() {
		return BEST_MENGE;
	}

	public void setBEST_MENGE(Float bEST_MENGE) {
		BEST_MENGE = bEST_MENGE;
	}

	public Float getBOX() {
		return BOX;
	}

	public void setBOX(Float bOX) {
		BOX = bOX;
	}

	public Float getBAS_PRICE_CONTENT() {
		return BAS_PRICE_CONTENT;
	}

	public void setBAS_PRICE_CONTENT(Float bAS_PRICE_CONTENT) {
		BAS_PRICE_CONTENT = bAS_PRICE_CONTENT;
	}
	
	public String getBAS_PRICE_CONT_MEASURE_UNIT() {
		return BAS_PRICE_CONT_MEASURE_UNIT;
	}

	public void setBAS_PRICE_CONT_MEASURE_UNIT(
			String bAS_PRICE_CONT_MEASURE_UNIT) {
		BAS_PRICE_CONT_MEASURE_UNIT = bAS_PRICE_CONT_MEASURE_UNIT;
	}
	
	public String getCOUNTRY_OF_ORIG() {
		return COUNTRY_OF_ORIG;
	}

	public void setCOUNTRY_OF_ORIG(String cOUNTRY_OF_ORIG) {
		COUNTRY_OF_ORIG = cOUNTRY_OF_ORIG;
	}

	public String getFLOW_TYPE() {
		return FLOW_TYPE;
	}

	public void setFLOW_TYPE(String fLOW_TYPE) {
		FLOW_TYPE = fLOW_TYPE;
	}

}
