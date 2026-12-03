package consulo.javascript.debugger.browser;

import com.github.kklisura.cdt.protocol.commands.Debugger;
import consulo.application.ReadAction;
import consulo.builtinWebServer.BuiltInServerManager;
import consulo.builtinWebServer.webServer.PathInfo;
import consulo.builtinWebServer.webServer.WebServerPathToFileManager;
import consulo.execution.ExecutionResult;
import consulo.execution.debug.XDebugSession;
import consulo.execution.debug.breakpoint.XLineBreakpoint;
import consulo.javascript.debugger.cdt.CDTProcessBase;
import consulo.javascript.debugger.cdt.ChromeDevToolsFactory;
import consulo.process.ExecutionException;
import consulo.project.Project;
import consulo.util.io.Url;
import consulo.util.io.Urls;
import consulo.virtualFileSystem.VirtualFile;
import consulo.virtualFileSystem.VirtualFileManager;
import org.jspecify.annotations.Nullable;

import java.util.ArrayList;
import java.util.List;

/**
 * @author VISTALL
 * @since 2026-02-15
 */
public class BrowserCDTDebugProcess extends CDTProcessBase {
    private final @Nullable Url myPageUrl;

    public BrowserCDTDebugProcess(XDebugSession session, ExecutionResult result, @Nullable String pageUrl) throws ExecutionException {
        super(session, result);
        myPageUrl = pageUrl == null ? null : Urls.parseEncoded(pageUrl);
    }

    public void init(SessionHolder.BrowserSession session) {
        initTools(ChromeDevToolsFactory.create(new ProxyWebSocketService(session)));
    }

    /**
     * The browser extension enables the debugger agent before the IDE is told about the attach, so the scriptParsed events
     * of the scripts already loaded are gone. Enabling the agent again makes it report them to this process.
     */
    @Override
    protected void initOthers() {
        invoke(devTools -> {
            Debugger debugger = devTools.getDebugger();
            debugger.disable();
            debugger.enable();
        });

        super.initOthers();
    }

    /**
     * A page served by the built-in web server loads the scripts of the project over http, so a breakpoint of a local file
     * is also bound to the file's url on that server, with the scheme and authority of the debugged page.
     */
    @Override
    protected List<String> getScriptUrls(XLineBreakpoint<?> lineBreakpoint) {
        List<String> urls = new ArrayList<>(super.getScriptUrls(lineBreakpoint));
        Url pageUrl = myPageUrl;
        if (pageUrl == null || !BuiltInServerManager.getInstance().isOnBuiltInWebServer(pageUrl)) {
            return urls;
        }

        VirtualFile file = VirtualFileManager.getInstance().findFileByUrl(lineBreakpoint.getFileUrl());
        if (file == null) {
            return urls;
        }

        Project project = getSession().getProject();
        PathInfo pathInfo = WebServerPathToFileManager.getInstance(project).getPathInfo(file);
        if (pathInfo == null) {
            return urls;
        }

        String prefix = pageUrl.getScheme() + "://" + pageUrl.getAuthority() + "/" + project.getName() + "/";
        urls.add(prefix + pathInfo.getPath());

        String rootLessPath = pathInfo.getRootLessPathIfPossible();
        if (rootLessPath != null && !rootLessPath.equals(pathInfo.getPath())) {
            urls.add(prefix + rootLessPath);
        }
        return urls;
    }

    @Override
    protected @Nullable VirtualFile findFileByScriptUrl(String scriptUrl) {
        Url url = Urls.parseEncoded(scriptUrl);
        if (url != null && BuiltInServerManager.getInstance().isOnBuiltInWebServer(url)) {
            Project project = getSession().getProject();
            String projectPrefix = "/" + project.getName() + "/";
            String path = url.getPath();
            if (path.startsWith(projectPrefix)) {
                String relativePath = path.substring(projectPrefix.length());
                VirtualFile file = ReadAction.compute(() -> WebServerPathToFileManager.getInstance(project).findVirtualFile(relativePath));
                if (file != null) {
                    return file;
                }
            }
        }
        return super.findFileByScriptUrl(scriptUrl);
    }
}
