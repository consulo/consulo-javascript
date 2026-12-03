package consulo.javascript.debugger.browser.transport;

import com.google.gson.Gson;
import com.google.gson.JsonElement;
import com.google.gson.JsonParser;
import consulo.annotation.component.ExtensionImpl;
import consulo.builtinWebServer.webSocket.WebSocketAccepter;
import consulo.builtinWebServer.webSocket.WebSocketConnection;
import consulo.execution.debug.XDebugSession;
import consulo.execution.ui.console.ConsoleViewContentType;
import consulo.javascript.debugger.browser.BrowserCDTDebugProcess;
import consulo.javascript.debugger.browser.BrowserResizePresets;
import consulo.javascript.debugger.browser.BrowserSourceUpdater;
import consulo.javascript.debugger.browser.SessionHolder;
import consulo.javascript.debugger.cdt.CDTProcessBase;
import consulo.logging.Logger;
import jakarta.inject.Inject;

import java.nio.charset.StandardCharsets;
import java.util.Map;

/**
 * @author VISTALL
 * @since 2020-06-15
 */
@ExtensionImpl
public class ExtensionWebSocketAccepter implements WebSocketAccepter {
    public static final Gson GSON = new Gson();

    private static final Logger LOG = Logger.getInstance(ExtensionWebSocketAccepter.class);

    private final SessionHolder mySessionHolder;
    private final BrowserResizePresets myResizePresets;

    @Inject
    public ExtensionWebSocketAccepter(SessionHolder sessionHolder, BrowserResizePresets resizePresets) {
        mySessionHolder = sessionHolder;
        myResizePresets = resizePresets;
    }

    @Override
    public void accept(WebSocketConnection webSocketConnection, byte[] bytes) {
        accept(webSocketConnection, new String(bytes, StandardCharsets.UTF_8));
    }

    @Override
    public void accept(WebSocketConnection conn, String text) {
        try {
            SessionHolder.BrowserSession session = null;

            Object jsonObject = GSON.fromJson(text, Object.class);
            if (jsonObject instanceof Map map) {
                Object message = map.get("message");

                if (message instanceof String messageStr) {
                    switch (messageStr) {
                        case "load_resize_options": {
                            conn.send(GSON.toJson(Map.of(
                                "message", "load_resize_options",
                                "resizeOptions", myResizePresets.getPresetsJson()
                            )));
                            break;
                        }
                        case "save_resize_options": {
                            // re-read the raw json, Gson maps every number of an untyped tree to a double
                            JsonElement resizeOptions = JsonParser.parseString(text).getAsJsonObject().get("resizeOptions");
                            if (resizeOptions != null && resizeOptions.isJsonArray()) {
                                myResizePresets.setPresetsJson(resizeOptions.toString());
                            }
                            break;
                        }
                        case "resource_changed": {
                            // a resource edited in Chrome DevTools: {resource: {url, type}, content}
                            if (map.get("resource") instanceof Map resource
                                && resource.get("url") instanceof String url
                                && map.get("content") instanceof String content) {
                                BrowserSourceUpdater.update(mySessionHolder, url, content);
                            }
                            break;
                        }
                        case "init": {
                            String url = (String) map.get("url");
                            int tabId = getInt(map.get("tabId"));

                            session = mySessionHolder.initNew(url, tabId, conn);

                            conn.send(GSON.toJson(new InitResponse(tabId, session != null)));
                            if (session != null) {
                                conn.send(GSON.toJson(new AttachDebuggerResponse(tabId)));
                            }
                            break;
                        }
                        case "debugger_detached": {
                            int tabId = getInt(map.get("tabId"));

                            session = mySessionHolder.find(tabId);

                            if (session != null) {
                                CDTProcessBase debugProcess = session.getDebugProcess();

                                XDebugSession xDebugSession = debugProcess.getSession();

                                xDebugSession.getConsoleView().print("Browser disconnected\n", ConsoleViewContentType.LOG_INFO_OUTPUT);

                                debugProcess.getProcessHandler().destroyProcess();
                            }
                            break;
                        }
                        case "debugger_command_response": {
                            int tabId = getInt(map.get("tabId"));

                            session = mySessionHolder.find(tabId);

                            if (session != null) {
                                Object response = map.get("response");

                                String responseJson = GSON.toJson(response);

                                session.fireHandlers(responseJson);
                            }
                            break;
                        }
                        case "debugger_attached": {
                            int tabId = getInt(map.get("tabId"));

                            session = mySessionHolder.find(tabId);

                            if (session != null) {
                                BrowserCDTDebugProcess debugProcess = session.getDebugProcess();

                                XDebugSession xDebugSession = debugProcess.getSession();

                                debugProcess.init(session);

                                xDebugSession.getConsoleView().print("Browser connected\n", ConsoleViewContentType.LOG_INFO_OUTPUT);
                            }

                            break;
                        }
                    }
                }
            }
        }
        catch (Exception e) {
            LOG.warn("Failed to handle message of the browser extension: " + text, e);
        }
    }

    private static int getInt(Object value) {
        if (value instanceof Number number) {
            return number.intValue();
        }

        if (value instanceof String str) {
            return Integer.parseInt(str);
        }

        throw new UnsupportedOperationException(value + " is not number");
    }
}
