package net.metrosystems.ufm.common.webservice.OBU;

import java.util.List;

import javax.xml.bind.annotation.XmlRootElement;

@XmlRootElement(name="obusalesrequestentity")
public class OBUSalesReqEntity {
	
	public List<OBUSalesReqArtEntity> getArtlist() {
		return artlist;
	}

	public void setArtlist(List<OBUSalesReqArtEntity> artList) {
		this.artlist = artList;
	}

	List<OBUSalesReqArtEntity> artlist;

}
