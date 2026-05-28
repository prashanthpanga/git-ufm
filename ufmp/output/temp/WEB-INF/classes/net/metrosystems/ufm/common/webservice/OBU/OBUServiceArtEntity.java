package net.metrosystems.ufm.common.webservice.OBU;


public class OBUServiceArtEntity {
    //private Long projId;
	private Long saleOrdNum;
	private Long tid;
	private int artNumber;
	private int var;
	private int bundle;
	private String orderDate;
	private String deliveryDate;
	private int storeId;
	private int wish;	
	private int dcNo;
	
	
	

	public OBUServiceArtEntity( Long saleOrdNum ,Long tid,int artNumber, int var, int bundle,String orderDate,
			String deliveryDate, int storeId , int wish,int dcNo) {
		super();
		//this.projId = projId;
		this.saleOrdNum = saleOrdNum;
		this.tid = tid ;
		this.artNumber = artNumber;
		this.var = var;
		this.bundle = bundle;
		this.orderDate =orderDate;
		this.deliveryDate = deliveryDate;		
		this.storeId = storeId;
		this.wish = wish;		
		this.dcNo=dcNo;
		
	}

	/*public Long getProjId() {
		return projId;
	}

	public void setProjId(Long projId) {
		this.projId = projId;
	}*/

	public Long getTid() {
		return tid;
	}

	public void setTid(Long tid) {
		this.tid = tid;
	}

	public String getOrderDate() {
		return orderDate;
	}

	public void setOrderDate(String orderDate) {
		this.orderDate = orderDate;
	}

	public Long getSaleOrdNum() {
		return saleOrdNum;
	}



	public void setSaleOrdNum(Long saleOrdNum) {
		this.saleOrdNum = saleOrdNum;
	}



	public int getStoreId() {
		return storeId;
	}



	public void setStoreId(int storeId) {
		this.storeId = storeId;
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

	public String getDeliveryDate() {
		return deliveryDate;
	}

	public void setDeliveryDate(String deliveryDate) {
		this.deliveryDate = deliveryDate;
	}
	
	
	
	public int getDcNo() {
		return dcNo;
	}

	public void setDcNo(int dcNo) {
		this.dcNo = dcNo;
	}
	
	
	public OBUServiceArtEntity() {
		// TODO Auto-generated constructor stub
	}
	

}
