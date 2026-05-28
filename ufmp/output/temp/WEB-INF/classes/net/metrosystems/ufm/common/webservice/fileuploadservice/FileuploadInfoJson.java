package net.metrosystems.ufm.common.webservice.fileuploadservice;

public class FileuploadInfoJson {
	
	private String processType;
	private String artNumber;
	private String varNr;
	private String gebiNr;
	private String sid;
	private long quantity;
	private String deliveryDayStore;
	private String supplier;
	private String dcNr;
	private long price;
	private String remarks;
	
	public FileuploadInfoJson(){
		super();
	}
	
	public FileuploadInfoJson(String processType,String artNumber,String varNr,String gebiNr,String sid,long quantity,String deliveryDayStore,String supplier,String dcNr,long price,String remarks){
		super();
		this.processType = processType;
		this.artNumber = artNumber;
		this.varNr = varNr;
		this.gebiNr = gebiNr;
		this.sid = sid;
		this.quantity = quantity;
		this.deliveryDayStore = deliveryDayStore;
		this.supplier = supplier;
		this.dcNr = dcNr;
		this.price = price;
		this.remarks = remarks;
				
				
	}
	
	public String getProcessType() {
		return processType;
	}
	public void setProcessType(String processType) {
		this.processType = processType;
	}
	
	public String getArtNumber() {
		return artNumber;
	}
	public void setArtNumber(String artNumber) {
		this.artNumber = artNumber;
	}
	
	public String getVarNr() {
		return varNr;
	}
	public void setVarNr(String varNr) {
		this.varNr = varNr;
	}
	
	public String getGebiNr() {
		return gebiNr;
	}
	public void setGebiNr(String gebiNr) {
		this.gebiNr = gebiNr;
	}
	
	
	public String getSid() {
		return sid;
	}
	public void setSid(String sid) {
		this.sid = sid;
	}
	
	public long getQuantity() {
		return quantity;
	}
	public void setQuantity(long quantity) {
		this.quantity = quantity;
	}
	
	public String getDeliveryDayStore() {
		return deliveryDayStore;
	}
	public void setDeliveryDayStore(String deliveryDayStore) {
		this.deliveryDayStore = deliveryDayStore;
	}
	
	public String getSupplier() {
		return supplier;
	}
	public void setSupplier(String supplier) {
		this.supplier = supplier;
	}
	
	public String getDcNr() {
		return dcNr;
	}
	public void setDcNr(String dcNr) {
		this.dcNr = dcNr;
	}
	
	public long getPrice() {
		return price;
	}
	public void setPrice(long price) {
		this.price = price;
	}
	
	public String getRemarks() {
		return remarks;
	}
	public void setRemarks(String remarks) {
		this.remarks = remarks;
	}
	
}
