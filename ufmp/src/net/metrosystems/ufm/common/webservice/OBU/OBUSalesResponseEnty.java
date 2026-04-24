package net.metrosystems.ufm.common.webservice.OBU;

import java.util.List;

import com.fasterxml.jackson.annotation.JsonPropertyOrder;

@JsonPropertyOrder({"statusCode", "statusMessage"})
public class OBUSalesResponseEnty {

	private List<OBUSalesResArtEntity> artList;
	private String statusMessage;
	
	
	public OBUSalesResponseEnty() {
		super();
	}

	public OBUSalesResponseEnty(List<OBUSalesResArtEntity> artData, String statusMsg) {
		super();
		this.artList = artData;
		this.statusMessage = statusMsg;
	}
	
	public List<OBUSalesResArtEntity> getArtList() {
		return artList;
	}

	public void setArtList(List<OBUSalesResArtEntity> artList) {
		this.artList = artList;
	}

	public String getStatusMessage() {
		return statusMessage;
	}

	public void setStatusMessage(String statusMessage) {
		this.statusMessage = statusMessage;
	}

	
	
	

}
