package consulo.javascript.debugger.browser;

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import consulo.annotation.component.ComponentScope;
import consulo.annotation.component.ServiceAPI;
import consulo.annotation.component.ServiceImpl;
import consulo.component.persist.PersistentStateComponent;
import consulo.component.persist.State;
import consulo.component.persist.Storage;
import consulo.util.xml.serializer.XmlSerializerUtil;
import jakarta.inject.Singleton;
import org.jspecify.annotations.Nullable;

/**
 * The window size presets of the Chrome extension (desktop, tablet, phone...). The extension loads them when it connects and
 * saves them back when they are edited in its options page, so they are kept as the json array the extension uses.
 *
 * @author VISTALL
 * @since 2026-12-04
 */
@Singleton
@State(name = "JavaScriptBrowserResizePresets", storages = @Storage("javascript.browser.xml"))
@ServiceAPI(ComponentScope.APPLICATION)
@ServiceImpl
public class BrowserResizePresets implements PersistentStateComponent<BrowserResizePresets.PresetsState> {
    public static class PresetsState {
        public @Nullable String presetsJson;
    }

    private final PresetsState myState = new PresetsState();

    public String getPresetsJson() {
        String presetsJson = myState.presetsJson;
        return presetsJson != null ? presetsJson : createDefaultPresets().toString();
    }

    public void setPresetsJson(String presetsJson) {
        myState.presetsJson = presetsJson;
    }

    @Override
    public PresetsState getState() {
        return myState;
    }

    @Override
    public void loadState(PresetsState state) {
        XmlSerializerUtil.copyBean(state, myState);
    }

    private static JsonArray createDefaultPresets() {
        JsonArray presets = new JsonArray();
        presets.add(preset("DESKTOP", "Desktop", 1366, 768, true));
        presets.add(preset("WIDESCREEN", "Widescreen", 1920, 1080, false));
        presets.add(preset("NETBOOK", "Netbook", 1024, 600, false));
        presets.add(preset("TABLET_LANDSCAPE", "Tablet Landscape", 1024, 768, true));
        presets.add(preset("TABLET_PORTRAIT", "Tablet Portrait", 768, 1024, true));
        presets.add(preset("SMARTPHONE_LANDSCAPE", "Smartphone Landscape", 844, 390, true));
        presets.add(preset("SMARTPHONE_PORTRAIT", "Smartphone Portrait", 390, 844, true));
        return presets;
    }

    private static JsonObject preset(String type, String displayName, int width, int height, boolean showInToolbar) {
        JsonObject preset = new JsonObject();
        preset.addProperty("type", type);
        preset.addProperty("displayName", displayName);
        preset.addProperty("width", width);
        preset.addProperty("height", height);
        preset.addProperty("showInToolbar", showInToolbar);
        preset.addProperty("isDefault", true);
        return preset;
    }
}
