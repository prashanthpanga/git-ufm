package net.metrosystems.ufm.common.webservice.OBU;

import java.util.List;

import com.fasterxml.jackson.annotation.JsonPropertyOrder;

@JsonPropertyOrder({"artList", "statusMessage"})
public class OBUResponseEnty {

	private List<OBUServiceResEntity> artList;
	private String statusMessage;

	public OBUResponseEnty() {
		super();
	}

	public OBUResponseEnty(List<OBUServiceResEntity> artData, String statusMsg) {
		super();
		this.artList = artData;
		this.statusMessage = statusMsg;
	}
	
	public List<OBUServiceResEntity> getArtList() {
		return artList;
	}

	public void setArtList(List<OBUServiceResEntity> artList) {
		this.artList = artList;
	}

	public String getStatusMessage(){
		return statusMessage;
	}
	
	public void setStatusMessage(String statusMsg){
		this.statusMessage = statusMsg;
	}

}
