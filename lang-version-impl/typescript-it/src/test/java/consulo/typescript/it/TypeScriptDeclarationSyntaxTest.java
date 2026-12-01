/*
 * Copyright 2013-2026 consulo.io
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package consulo.typescript.it;

import consulo.application.ReadAction;
import consulo.it.AllowLogError;
import consulo.it.CodeInsightTestFixture;
import consulo.it.HeadlessProjectExtension;
import consulo.language.psi.PsiErrorElement;
import consulo.language.psi.PsiFile;
import consulo.language.psi.util.PsiTreeUtil;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * The syntax of the declaration files of {@code @types/node} and {@code @types/vscode}: a parse error in a
 * {@code declare module "fs" { ... }} loses the declarations after it.
 *
 * @since 2026-12-01
 */
@ExtendWith(HeadlessProjectExtension.class)
// the highlighting passes of the XML plugin aren't on the classpath, nor Jaxen for the language injection configuration
@AllowLogError({"consulo.component.internal.NewExtensionPointImpl", "consulo.language.inject.advanced.Configuration"})
public class TypeScriptDeclarationSyntaxTest {
    @Test
    public void testImplementsGeneric(CodeInsightTestFixture fixture) throws Exception {
        assertParsed(fixture, "declare module \"fs\" {\n    export class Dir implements AsyncIterable<Dirent> {\n    }\n    export function existsSync(path: string): boolean;\n}\n");
    }

    @Test
    public void testImplementsTuple(CodeInsightTestFixture fixture) throws Exception {
        assertParsed(fixture, "declare module \"url\" {\n    class URLSearchParams implements Iterable<[string, string]> {\n    }\n}\n");
    }

    @Test
    public void testExtendsGeneric(CodeInsightTestFixture fixture) throws Exception {
        assertParsed(fixture, "class A<T> {}\nclass B extends A<string> implements Iterable<number> {}\nclass C extends mixin(A) {}\n");
    }

    @Test
    public void testExportNamespace(CodeInsightTestFixture fixture) throws Exception {
        assertParsed(fixture, "declare module \"dns\" {\n    export function lookup(hostname: string): void;\n    export namespace lookup {\n        function __promisify__(hostname: string): Promise<string>;\n    }\n}\n");
    }

    @Test
    public void testExportImportAlias(CodeInsightTestFixture fixture) throws Exception {
        assertParsed(fixture, "declare module \"buffer\" {\n    export import atob = globalThis.atob;\n}\n");
    }

    @Test
    public void testExportEqualsQualified(CodeInsightTestFixture fixture) throws Exception {
        assertParsed(fixture, "declare module \"console\" {\n    export = globalThis.console;\n}\n");
    }

    @Test
    public void testExportDefaultAsDefault(CodeInsightTestFixture fixture) throws Exception {
        assertParsed(fixture, "declare module \"node:cluster\" {\n    export { default as default } from \"cluster\";\n}\n");
    }

    @Test
    public void testImportTypes(CodeInsightTestFixture fixture) throws Exception {
        assertParsed(fixture, """
            type _Blob = typeof globalThis extends { onmessage: any; Blob: any } ? {} : import("buffer").Blob;
            interface Assert extends Pick<typeof import("assert"), "ok"> {}
            type Os = typeof import("node:os").constants.dlopen;
            declare function createServer<
                Response extends typeof ServerResponse<InstanceType<Request>> = typeof ServerResponse,
            >(): void;
            """);
    }

    /**
     * The annotator of JavaScript checks the methods of an implemented interface for ECMAScript 4 only: a declaration
     * class of TypeScript has no bodies (and a method of an object type has no class).
     */
    @Test
    public void testHighlightingOfImplements(CodeInsightTestFixture fixture) throws Exception {
        fixture.configureByText("implements.d.ts", """
            interface Named {
                name(): string;
                readonly tag: { get(): number };
            }
            declare class Dir implements Named, AsyncIterable<string> {
            }
            """);
        fixture.doHighlighting();
    }

    private static void assertParsed(CodeInsightTestFixture fixture, String text) throws Exception {
        PsiFile file = fixture.configureByText("declarations.d.ts", text);
        PsiErrorElement error = ReadAction.compute(() -> PsiTreeUtil.findChildOfType(file, PsiErrorElement.class));
        assertNull(error, () -> ReadAction.compute(() -> error.getErrorDescription() + " at " + error.getTextOffset()
            + ": " + text.substring(error.getTextOffset(), Math.min(text.length(), error.getTextOffset() + 30))));
    }
}
