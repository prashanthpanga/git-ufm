package net.metrosystems.base.web;

import org.apache.wicket.Application;
import org.apache.wicket.DefaultPageManagerProvider;
import org.apache.wicket.pageStore.IDataStore;
import org.apache.wicket.pageStore.IPageStore;
import org.apache.wicket.serialize.ISerializer;
import org.apache.wicket.settings.IStoreSettings;

public class NoSerializationPageManagerProvider extends
		DefaultPageManagerProvider {

	public NoSerializationPageManagerProvider(Application application) {
		super(application);
	}

	@Override
	protected IPageStore newPageStore(IDataStore dataStore) {
		int inmemoryCacheSize = getStoreSettings().getInmemoryCacheSize();
		ISerializer pageSerializer = application.getFrameworkSettings()
				.getSerializer();
		return new UFMPageStore(pageSerializer, dataStore,
				inmemoryCacheSize);
	}

	IStoreSettings getStoreSettings() {
		return application.getStoreSettings();
	}

}