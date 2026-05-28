package net.metrosystems.ufm.common.webservice.OBU;

import java.util.List;

import javax.xml.bind.annotation.XmlRootElement;



@XmlRootElement(name="oburequestentity")
public class OBURequestEntity {
	
	
	public List<OBUServiceArtEntity> getArtlist() {
		return artlist;
	}

	public void setArtlist(List<OBUServiceArtEntity> artList) {
		this.artlist = artList;
	}

	List<OBUServiceArtEntity> artlist;

}