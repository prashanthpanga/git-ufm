package net.metrosystems.ufm.common.webservice.OBU;

public class OBUSalesResArtEntity {

	public OBUSalesResArtEntity() {
		// TODO Auto-generated constructor stub
	}
	public OBUSalesResArtEntity(int artNumber, int var, int bundle, int store,
			String match, String promo_sales, String std_sales, String menge_stk) {
		super();
		this.artNumber = artNumber;
		this.var = var;
		this.bundle = bundle;
		this.store = store;
		this.match = match;
		this.promo_sales = promo_sales;
		this.std_sales = std_sales;
		this.menge_stk = menge_stk;
	}
	private int artNumber;
	
	private int var;
	private int bundle;
	private int store;
	private String match;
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
	public int getStore() {
		return store;
	}
	public void setStore(int store) {
		this.store = store;
	}
	public String getMatch() {
		return match;
	}
	public void setMatch(String match) {
		this.match = match;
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
}
