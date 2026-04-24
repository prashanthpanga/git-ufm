package net.metrosystems.ufm.common.webservice.bbd;

import net.metrosystems.ufm.common.webservice.bbd.BBDOrderInfoJson;

import com.fasterxml.jackson.annotation.JsonPropertyOrder;
	
	@JsonPropertyOrder({"status", "reason", "orderInfoJson"})
public class BBDResponseEntity {
	private String status;
	private String reason;
	private BBDOrderInfoJson orderInfoJson;

	public BBDResponseEntity() {
		super();
	}

	public BBDResponseEntity(String status) {
		this.status = status;
	}

	public void setStatus(String status) {
		this.status = status;
	}

	public String getStatus() {
		return status;
	}

	public void setReason(String reason) {
		this.reason = reason;
	}

	public String getReason() {
		return reason;
	}

	public void setJsonOrder(BBDOrderInfoJson jsonOrder) {
		this.orderInfoJson = jsonOrder;
	}

	public BBDOrderInfoJson getJsonOrder() {
		return orderInfoJson;
	}

}

	
