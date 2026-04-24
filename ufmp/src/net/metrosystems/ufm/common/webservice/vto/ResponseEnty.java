package net.metrosystems.ufm.common.webservice.vto;

import com.fasterxml.jackson.annotation.JsonPropertyOrder;

@JsonPropertyOrder({"status", "reason", "jsonOrder"})
public class ResponseEnty {

	private String status;
	private String reason;
	private JsonOrder jsonOrder;


	public ResponseEnty() {
		super();
	}

	public ResponseEnty(String status) {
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
	
	public void setJsonOrder(JsonOrder jsonOrder) {
		this.jsonOrder = jsonOrder;
	}

	public JsonOrder getJsonOrder() {
		return jsonOrder;
	}

}
