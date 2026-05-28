package net.metrosystems.ufm.common.webservice.vto;

import com.fasterxml.jackson.annotation.JsonPropertyOrder;

@JsonPropertyOrder({"status", "reason", "delDateOrder"})
public class DelDateOrdUpdResponseEnty {
	private String status;
	private String reason;
	private DelDateOrder delDateOrder;

	public DelDateOrdUpdResponseEnty() {
		super();
	}

	public String getStatus() {
		return status;
	}

	public void setStatus(String status) {
		this.status = status;
	}

	public String getReason() {
		return reason;
	}

	public void setReason(String reason) {
		this.reason = reason;
	}

	public DelDateOrder getDelDateOrder() {
		return delDateOrder;
	}

	public void setDelDateOrder(DelDateOrder delDateOrder) {
		this.delDateOrder = delDateOrder;
	}
}
