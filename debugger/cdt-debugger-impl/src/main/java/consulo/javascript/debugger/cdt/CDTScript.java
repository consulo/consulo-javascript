package consulo.javascript.debugger.cdt;

import consulo.util.concurrent.coroutine.Coroutine;
import consulo.navigation.NavigationResult;
import consulo.navigation.NavigationRequest;
import consulo.navigation.Navigatable;
import consulo.javascript.debugger.cdt.sourcemap.SourceMapLoader;
import consulo.javascript.debugger.cdt.sourcemap.SourceMap;
import com.github.kklisura.cdt.protocol.events.debugger.ScriptParsed;
import com.github.kklisura.cdt.protocol.types.debugger.ScriptLanguage;
import consulo.javascript.debugger.JavaScriptFileInfo;
import consulo.javascript.icon.JavaScriptIconGroup;
import consulo.language.editor.FileColorManager;
import consulo.navigation.OpenFileDescriptorFactory;
import consulo.project.Project;
import consulo.ui.color.ColorValue;
import consulo.ui.image.Image;
import consulo.virtualFileSystem.VirtualFile;
import consulo.virtualFileSystem.VirtualFileManager;
import consulo.virtualFileSystem.util.VirtualFileUtil;
import org.jspecify.annotations.Nullable;

import java.util.function.Function;

/**
 * @author VISTALL
 * @since 2026-02-15
 */
public class CDTScript implements JavaScriptFileInfo {
    private final String myId;
    private final String myUrl;
    private final Project myProject;
    private final ScriptLanguage myScriptLanguage;
    private final @Nullable String mySourceMapUrl;
    private final Function<String, @Nullable VirtualFile> myFileResolver;

    private volatile @Nullable SourceMap mySourceMap;
    private volatile boolean mySourceMapLoaded;

    public CDTScript(Project project, ScriptParsed scriptParsed) {
        this(project, scriptParsed, url -> VirtualFileManager.getInstance().findFileByUrl(url));
    }

    public CDTScript(Project project, ScriptParsed scriptParsed, Function<String, @Nullable VirtualFile> fileResolver) {
        myProject = project;
        myFileResolver = fileResolver;
        myId = scriptParsed.getScriptId();
        myUrl = scriptParsed.getUrl();
        myScriptLanguage = scriptParsed.getScriptLanguage();
        mySourceMapUrl = scriptParsed.getSourceMapURL();
    }

    public String getId() {
        return myId;
    }

    public String getUrl() {
        return myUrl;
    }

    /** The script's source map, loaded on first use; null when it declares none or it cannot be read. */
    public @Nullable SourceMap getSourceMap() {
        if (!mySourceMapLoaded) {
            synchronized (this) {
                if (!mySourceMapLoaded) {
                    mySourceMap = SourceMapLoader.load(myUrl, mySourceMapUrl);
                    mySourceMapLoaded = true;
                }
            }
        }
        return mySourceMap;
    }

    public boolean hasSourceMap() {
        return mySourceMapUrl != null && !mySourceMapUrl.isBlank();
    }

    public @Nullable VirtualFile toVirtualFile() {
        return myFileResolver.apply(myUrl);
    }

    @Override
    public String getPath() {
        return/* myId + ":" +*/ VirtualFileUtil.urlToPath(myUrl);
    }

    @Override
    public Image getIcon() {
        return switch (myScriptLanguage) {
            case JAVA_SCRIPT -> JavaScriptIconGroup.javascript();
            case WEB_ASSEMBLY ->
                // TODO web assembly icon
                JavaScriptIconGroup.javascript();
        };
    }

    @Nullable
    @Override
    public ColorValue getFileStatusColor() {
        VirtualFile virtualFile = toVirtualFile();
        if (virtualFile != null) {
            return FileColorManager.getInstance(myProject).getFileColorValue(virtualFile);
        }
        return null;
    }

    @Override
    public Coroutine<NavigationRequest, NavigationResult> navigateAsync() {
        return Navigatable.navigationTo(request -> {
            VirtualFile file = toVirtualFile();
            return file == null ? null : OpenFileDescriptorFactory.getInstance(myProject).newBuilder(file).build();
        });
    }
}
