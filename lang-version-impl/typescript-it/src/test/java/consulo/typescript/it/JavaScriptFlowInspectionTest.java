package consulo.typescript.it;

import com.sixrr.inspectjs.control.IfStatementWithIdenticalBranchesJSInspection;
import com.sixrr.inspectjs.dataflow.UnnecessaryLocalVariableJSInspection;
import consulo.application.ReadAction;
import consulo.it.AllowLogError;
import consulo.it.CodeInsightTestFixture;
import consulo.it.HeadlessProjectExtension;
import consulo.language.editor.rawHighlight.HighlightInfo;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * The data flow and control flow checks of JavaScript: a variable initialized by another variable is redundant only as a
 * copy of a local of the same function - a member of another object ({@code vscode.debug.activeDebugSession}) or a
 * global may change while the variable keeps its value; the branches of an if differ by the operands of their awaits.
 */
@ExtendWith(HeadlessProjectExtension.class)
@AllowLogError({"consulo.component.internal.NewExtensionPointImpl", "consulo.language.inject.advanced.Configuration"})
public class JavaScriptFlowInspectionTest {
    // headless, the problem descriptions are the localize keys
    private static final String REDUNDANT = "unnecessary.local.variable.problem.descriptor";
    private static final String IDENTICAL_BRANCHES = "ref.statement.with.identical.branches.error.string";

    @BeforeEach
    public void enableInspection(CodeInsightTestFixture fixture) throws Exception {
        fixture.enableInspections(UnnecessaryLocalVariableJSInspection.class, IfStatementWithIdenticalBranchesJSInspection.class);
    }

    @Test
    public void testMemberOfObject(CodeInsightTestFixture fixture) throws Exception {
        fixture.configureByText("member.js", """
            var debug = { session: null };
            async function f() {
                const session = debug.session;
                if (!session) {
                    return 1;
                }
                await session.request();
                return session.type;
            }
            """);
        assertEquals(List.of(), problems(fixture, REDUNDANT));
    }

    @Test
    public void testGlobal(CodeInsightTestFixture fixture) throws Exception {
        fixture.configureByText("global.js", """
            var current = null;
            function f() {
                var copy = current;
                current = 1;
                return copy;
            }
            """);
        assertEquals(List.of(), problems(fixture, REDUNDANT));
    }

    @Test
    public void testCopyOfLocal(CodeInsightTestFixture fixture) throws Exception {
        fixture.configureByText("copy.js", """
            function f(a) {
                var b = a;
                return b + 1;
            }
            """);
        assertEquals(List.of("b"), problems(fixture, REDUNDANT));
    }

    @Test
    public void testDifferentAwaits(CodeInsightTestFixture fixture) throws Exception {
        fixture.configureByText("await.js", """
            async function f(zip, run) {
                if (zip) {
                    await run('unzip');
                }
                else {
                    await run('tar');
                }
            }
            """);
        assertEquals(List.of(), problems(fixture, IDENTICAL_BRANCHES));
    }

    @Test
    public void testSameAwaits(CodeInsightTestFixture fixture) throws Exception {
        fixture.configureByText("same.js", """
            async function f(zip, run) {
                if (zip) {
                    await run('tar');
                }
                else {
                    await run('tar');
                }
            }
            """);
        assertEquals(1, problems(fixture, IDENTICAL_BRANCHES).size());
    }

    private static List<String> problems(CodeInsightTestFixture fixture, String key) throws Exception {
        List<HighlightInfo> infos = fixture.doHighlighting();
        String text = ReadAction.compute(() -> fixture.getFile().getText());
        return infos.stream()
            .filter(info -> info.getDescription().get().contains(key))
            .map(info -> text.substring(info.getStartOffset(), info.getEndOffset()))
            .toList();
    }
}
