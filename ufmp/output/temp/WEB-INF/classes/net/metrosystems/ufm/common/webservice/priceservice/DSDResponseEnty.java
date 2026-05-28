package net.metrosystems.ufm.common.webservice.priceservice;

import java.util.List;

import com.fasterxml.jackson.annotation.JsonPropertyOrder;

@JsonPropertyOrder({"orderEnty", "statusMessage"})
public class DSDResponseEnty {

	private List<DSDOrderEnty> orderEnty;
	private String statusMessage;

	public DSDResponseEnty() {
		super();
	}

	public DSDResponseEnty(List<DSDOrderEnty> orderData, String statusMsg) {
		super();
		this.orderEnty = orderData;
		this.statusMessage = statusMsg;
	}

	public List<DSDOrderEnty> getOrdersData() {
		return orderEnty;
	}

	public void setOrdersData(List<DSDOrderEnty> orderData) {
		this.orderEnty = orderData;
	}
	
	public String getStatusMessage(){
		return statusMessage;
	}
	
	public void setStatusMessage(String statusMsg){
		this.statusMessage = statusMsg;
	}

}
