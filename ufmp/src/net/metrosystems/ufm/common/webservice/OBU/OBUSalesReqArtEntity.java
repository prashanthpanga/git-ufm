package net.metrosystems.ufm.common.webservice.OBU;

public class OBUSalesReqArtEntity {
	private int artNumber;
	private int var;
	private int bundle;
	private int storeId;
	private String promo_sales;
	private String std_sales;
	private String menge_stk;
	
	public int getArtNumber() {
		return artNumber;
	}

	public void setArtNumber(int artNumber) {
		this.artNumber = artNumber;
	}

	public int getVar() {
		return var;
	}

	public void setVar(int var) {
		this.var = var;
	}

	public int getBundle() {
		return bundle;
	}

	public void setBundle(int bundle) {
		this.bundle = bundle;
	}

	public int getStoreId() {
		return storeId;
	}

	public void setStoreId(int storeId) {
		this.storeId = storeId;
	}

	public String getPromo_sales() {
		return promo_sales;
	}

	public void setPromo_sales(String promo_sales) {
		this.promo_sales = promo_sales;
	}

	public String getStd_sales() {
		return std_sales;
	}

	public void setStd_sales(String std_sales) {
		this.std_sales = std_sales;
	}

	public String getMenge_stk() {
		return menge_stk;
	}

	public void setMenge_stk(String menge_stk) {
		this.menge_stk = menge_stk;
	}

	public OBUSalesReqArtEntity(int artNumber, int var, int bundle,
			int storeId, String promo_sales, String std_sales, String menge_stk) {
		super();
		this.artNumber = artNumber;
		this.var = var;
		this.bundle = bundle;
		this.storeId = storeId;
		this.promo_sales = promo_sales;
		this.std_sales = std_sales;
		this.menge_stk = menge_stk;
	}
	
	public OBUSalesReqArtEntity() {
		// TODO Auto-generated constructor stub
	}
	
}
