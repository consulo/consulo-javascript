package consulo.javascript.debugger.browser;

import consulo.document.Document;
import consulo.document.FileDocumentManager;
import consulo.language.editor.WriteCommandAction;
import consulo.project.Project;
import consulo.ui.UIAction;
import consulo.util.concurrent.coroutine.Coroutine;
import consulo.util.concurrent.coroutine.CoroutineScope;
import consulo.virtualFileSystem.VirtualFile;

/**
 * Saves a resource edited in Chrome DevTools into its project file, when the resource belongs to a page debugged from the IDE.
 *
 * @author VISTALL
 * @since 2026-12-04
 */
public final class BrowserSourceUpdater {
    private BrowserSourceUpdater() {
    }

    public static void update(SessionHolder sessionHolder, String url, String content) {
        for (SessionHolder.BrowserSession session : sessionHolder.getSessions()) {
            BrowserCDTDebugProcess process = session.getDebugProcess();
            if (process == null) {
                continue;
            }

            VirtualFile file = process.findFileByScriptUrl(url);
            if (file == null || !file.isInLocalFileSystem()) {
                continue;
            }

            Project project = process.getSession().getProject();
            // documents are changed on the UI thread, inside a write command so the change can be undone
            CoroutineScope.launchAsync(project.coroutineContext(), () -> Coroutine.first(UIAction.<Object, Void>apply(ignored -> {
                FileDocumentManager documentManager = FileDocumentManager.getInstance();
                Document document = documentManager.getDocument(file);
                if (document != null && !document.getText().equals(content)) {
                    WriteCommandAction.runWriteCommandAction(project, () -> {
                        document.setText(content);
                        documentManager.saveDocument(document);
                    });
                }
                return null;
            })));
            return;
        }
    }
}
