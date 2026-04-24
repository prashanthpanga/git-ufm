package net.metrosystems.ufm.common.webservice.OBU;
import java.util.Date;

public class OBUServiceResEntity {
	private Long saleOrdNum;
    private Long tid;
 	private int artNumber;
	private int var;
	private int bundle;
	private int store;
	private String match;
	private int wish;
	private Long tidToupdate;
	private String orderType;
	private String delDate;
	
	
	
	

	public OBUServiceResEntity(Long saleOrdNum, Long tid, int artNumber, int var, int bundle,int store, String match, int wish,
			Long tidToupdate,String orderType,String delDate) {
		super();
		this.saleOrdNum = saleOrdNum;
		this.tid = tid;
		this.artNumber = artNumber;
		this.var = var;
		this.bundle = bundle;
		this.store = store;
		this.match =match;
		this.wish= wish;
		this.tidToupdate= tidToupdate;
		this.orderType=orderType;
		this.delDate=delDate;
	
		
	}

	public Long getSaleOrdNum() {
		return saleOrdNum;
	}

	public void setSaleOrdNum(Long saleOrdNum) {
		this.saleOrdNum = saleOrdNum;
	}

	public Long getTidToupdate() {
		return tidToupdate;
	}

	public void setTidToupdate(Long tidToupdate) {
		this.tidToupdate = tidToupdate;
	}

	public int getStore() {
		return store;
	}

	public void setStore(int store) {
		this.store = store;
	}

	public Long getTid() {
		return tid;
	}

	public void setTid(Long tid) {
		this.tid = tid;
	}

	public OBUServiceResEntity() {
		// TODO Auto-generated constructor stub
	}

	public int getWish() {
		return wish;
	}

	public void setWish(int wish) {
		this.wish = wish;
	}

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

	public String getMatch() {
		return match;
	}

	public void setMatch(String match) {
		this.match = match;
	}
	
	public String getOrderType() {
		return orderType;
	}

	public void setOrderType(String orderType) {
		this.orderType = orderType;
	}
	
	public String getDelDate() {
		return delDate;
	}
	
	public void setDelDate(String delDate) {
		this.delDate = delDate;
	}
	
	

}
