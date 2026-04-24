package net.metrosystems.ufm.common.webservice.fileuploadservice;

import java.util.List;

import javax.xml.bind.annotation.XmlRootElement;

import net.metrosystems.ufm.common.webservice.fileuploadservice.FileuploadInfoJson;

@XmlRootElement(name="orderrequest")
public class FileuploadServiceRequest {
	
	List<FileuploadInfoJson> items;

	public List<FileuploadInfoJson> getItems() {
		return items;
	}

	public void setItems(List<FileuploadInfoJson> items) {
		this.items = items;
	}
}
