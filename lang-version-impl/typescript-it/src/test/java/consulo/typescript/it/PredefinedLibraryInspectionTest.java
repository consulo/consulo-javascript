package consulo.typescript.it;

import com.intellij.lang.javascript.impl.inspections.JSUnresolvedFunctionInspection;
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
 * The function checks on the declarations of the standard library (issue #22): a TypeScript variable with a construct
 * signature ({@code declare var Date: DateConstructor}) is callable, a call fits one of the overloads.
 */
@ExtendWith(HeadlessProjectExtension.class)
// the highlighting passes of the XML plugin and the RegExp language of the JavaScript plugin aren't on the classpath, nor
// Jaxen for the language injection configuration (loaded on a roots change)
@AllowLogError({"consulo.component.internal.NewExtensionPointImpl", "consulo.language.inject.advanced.Configuration"})
public class PredefinedLibraryInspectionTest {
    // headless, the problem descriptions are the localize keys
    private static final String NOT_FUNCTION = "term.does.not.evaluate.to.function";
    private static final String PARAMETERS = "invalid.number.of.parameters";
    private static final String ARGUMENT_TYPE = "argument.type.mismatch";

    @BeforeEach
    public void enableWeb(CodeInsightTestFixture fixture) throws Exception {
        WebModules.enableWeb(fixture.getModule());
        fixture.enableInspections(JSUnresolvedFunctionInspection.class);
    }

    @Test
    public void testLibraryCalls(CodeInsightTestFixture fixture) throws Exception {
        String text = "var d = new Date();\n"
            + "var http = new XMLHttpRequest();\n"
            + "http.open('get', '/a', true);\n"
            + "http.open('get', '/a');\n"
            + "setInterval(function () {}, 1);\n";
        fixture.configureByText("calls.js", text);
        assertEquals(List.of(), problems(fixture, NOT_FUNCTION));
        assertEquals(List.of(), problems(fixture, PARAMETERS));
        assertEquals(List.of(), problems(fixture, ARGUMENT_TYPE));
    }

    /**
     * The argument types against TypeScript parameter types: the primitives are the JavaScript classes (a string literal
     * is a {@code string}), unions and other types the check can't evaluate are skipped (issue #22: XMLHttpRequest.open).
     */
    @Test
    public void testTypeScriptParameterTypes(CodeInsightTestFixture fixture) throws Exception {
        String declarations = fixture.addFileToProject("decl.d.ts",
            "declare function takesString(a: string): void;\n"
                + "declare function takesFlag(a: boolean): void;\n"
                + "declare function takesUnion(a: string | URL): void;\n").getVirtualFile().getUrl();
        WebModules.setDeclarations(fixture.getModule(), "Test", List.of(declarations));
        try {
            fixture.configureByText("args.js", "takesString('a');\ntakesFlag(true);\ntakesUnion(1);\n");
            assertEquals(List.of(), problems(fixture, ARGUMENT_TYPE));
        }
        finally {
            WebModules.setDeclarations(fixture.getModule(), "Test", List.of());
        }
    }

    /**
     * The check still runs: no overload of setInterval takes no arguments.
     */
    @Test
    public void testWrongArgumentCount(CodeInsightTestFixture fixture) throws Exception {
        fixture.configureByText("wrong.js", "setInterval();\n");
        assertEquals(1, problems(fixture, PARAMETERS).size());
    }

    /**
     * An async method of JavaScript returns a promise.
     */
    @Test
    public void testAsyncMethodReturnsPromise(CodeInsightTestFixture fixture) throws Exception {
        fixture.configureByText("async.js", "class AsyncView {\n  async load(refresh) {\n    return refresh;\n  }\n}\n"
            + "const view = new AsyncView();\nview.load(false).then(() => {});\nview.load(false).missing();\n");
        assertEquals(List.of("missing"), problems(fixture, "unresolved.function.name"));
    }

    /**
     * The overloads of a function of a module declared by name: each is wrapped by its export statement.
     */
    @Test
    public void testOverloadsOfDeclaredModule(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(CodeInsightTestFixture.SOURCE_ROOT + "/types/https.d.ts", """
            declare module "https" {
                export function get(options: string, callback?: (response: object) => void): object;
                export function get(url: string, options: object, callback?: (response: object) => void): object;
            }
            """);
        fixture.configureByText("overloads.js", "const https = require('https');\nhttps.get('u', {}, response => {});\nhttps.get('u');\n");
        assertEquals(List.of(), problems(fixture, PARAMETERS));
    }

    /**
     * A function of either module: (secure ? https : http).get(...) - the overloads of both, not any get by name.
     */
    @Test
    public void testMemberOfConditionalModule(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(CodeInsightTestFixture.SOURCE_ROOT + "/types/web.d.ts", """
            declare module "https" {
                export function get(url: string, options: object, callback?: (response: object) => void): object;
            }
            declare module "http" {
                export function get(url: string, options: object, callback?: (response: object) => void): object;
            }
            """);
        fixture.configureByText("either.js", "const http = require('http');\nconst https = require('https');\n"
            + "function f(url) {\n    (url.startsWith('http:') ? http : https).get(url, {}, response => {});\n}\n");
        assertEquals(List.of(), problems(fixture, PARAMETERS));
    }

    /**
     * A parameter typed by a type parameter of the method (on<K extends keyof Events>(event: K)): not a class to check.
     */
    @Test
    public void testTypeParameterArgument(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(CodeInsightTestFixture.SOURCE_ROOT + "/types/streams.d.ts", """
            declare module "streams" {
                interface Events {
                    error: (error: Error) => void;
                }
                class Output {
                    on<K extends keyof Events>(event: K, listener: Events[K]): this;
                }
                function create(): Output;
            }
            """);
        fixture.configureByText("events.js", "const streams = require('streams');\nconst output = streams.create();\n"
            + "output.on('error', error => {});\n");
        assertEquals(List.of(), problems(fixture, ARGUMENT_TYPE));
    }

    /**
     * new of a class of a declaration: the parameters of its constructor, else of the constructor it inherits.
     */
    @Test
    public void testConstructorOfDeclaredClass(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(CodeInsightTestFixture.SOURCE_ROOT + "/types/inline.d.ts", """
            declare module 'inline' {
                export class Range {
                    constructor(start: number, end: number);
                }
                export class InlineValueText {
                    constructor(range: Range, text: string);
                }
                export class Wider extends Range {
                }
            }
            """);
        fixture.configureByText("inline.js", "const inline = require('inline');\n"
            + "const a = new inline.InlineValueText(new inline.Range(1, 2), 'x');\nconst b = new inline.Wider(1, 2);\n");
        assertEquals(List.of(), problems(fixture, PARAMETERS));
        fixture.configureByText("missing.js", "const inline = require('inline');\nconst r = new inline.Range();\n");
        assertEquals(1, problems(fixture, PARAMETERS).size());
    }

    /**
     * The highlighted texts of the problems.
     */
    private static List<String> problems(CodeInsightTestFixture fixture, String key) throws Exception {
        List<HighlightInfo> infos = fixture.doHighlighting();
        String text = ReadAction.compute(() -> fixture.getFile().getText());
        return infos.stream()
            .filter(info -> info.getDescription().get().contains(key))
            .map(info -> text.substring(info.getStartOffset(), info.getEndOffset()))
            .toList();
    }
}
