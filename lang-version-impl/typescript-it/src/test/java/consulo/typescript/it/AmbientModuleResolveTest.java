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
import consulo.it.CodeInsightTestFixture;
import consulo.it.HeadlessProjectExtension;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiNamedElement;
import consulo.language.psi.PsiReference;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

/**
 * Modules declared by {@code declare module "name" { ... }} of a declaration file - {@code @types/node} declares the
 * built-in modules ({@code fs}, {@code node:fs}) so, {@code @types/vscode} the API of VS Code: imported by TypeScript,
 * required by JavaScript.
 *
 * @since 2026-12-01
 */
@ExtendWith(HeadlessProjectExtension.class)
public class AmbientModuleResolveTest {
    private static final String SRC = CodeInsightTestFixture.SOURCE_ROOT + "/";

    private static final String VSCODE = """
        declare module 'vscode' {
            export class Position {
                constructor(line: number, character: number);
                readonly line: number;
            }
            export namespace window {
                export function showInformationMessage(message: string): void;
            }
            export interface ExtensionContext {
                readonly globalState: object;
            }
        }
        """;

    // a class implementing a generic type before the function: a parse error there lost the declarations after it
    private static final String NODE_FS = """
        declare module "fs" {
            import { EventEmitter } from "node:events";
            export class Dir implements AsyncIterable<string> {
                readonly path: string;
            }
            export function readFileSync(path: string): string;
        }
        declare module "node:fs" {
            export * from "fs";
        }
        """;

    // the shape of @types/node: Writable in a namespace merged with class Stream, export = through an import alias
    private static final String NODE_STREAMS = """
        declare module "stream" {
            class Stream {
                pipe(): void;
            }
            namespace Stream {
                export { Stream };
            }
            namespace Stream {
                class Writable extends Stream {
                    destroy(error?: Error): this;
                }
            }
            export = Stream;
        }
        declare module "node:stream" {
            import stream = require("stream");
            export = stream;
        }
        declare module "fs" {
            import * as stream from "node:stream";
            export class WriteStream extends stream.Writable {
                close(): void;
            }
            export function createWriteStream(path: string): WriteStream;
        }
        """;

    @Test
    public void testSpecifierOfRequire(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/vscode.d.ts", VSCODE);
        PsiElement target = resolve(fixture, "spec.js", "const vscode = require('vs<caret>code');\n");
        assertEquals("vscode.d.ts", ReadAction.compute(() -> target.getContainingFile().getName()));
    }

    @Test
    public void testNamedImport(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/vscode.d.ts", VSCODE);
        PsiElement target = resolve(fixture, "named.ts", "import { Position } from 'vscode';\nnew Posi<caret>tion(1, 2);\n");
        assertNamed(target, "Position", "vscode.d.ts");
    }

    @Test
    public void testNamespaceImport(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/vscode.d.ts", VSCODE);
        PsiElement target = resolve(fixture, "star.ts", "import * as vscode from 'vscode';\nvscode.win<caret>dow.showInformationMessage('a');\n");
        assertNamed(target, "window", "vscode.d.ts");
    }

    @Test
    public void testRequireMember(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/vscode.d.ts", VSCODE);
        PsiElement target = resolve(fixture, "req.js", "const vscode = require('vscode');\nvscode.win<caret>dow.showInformationMessage('a');\n");
        assertNamed(target, "window", "vscode.d.ts");
    }

    /**
     * On through a namespace of the module: {@code window} is not a global name, its members are found in its block.
     */
    @Test
    public void testRequireNamespaceMember(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/vscode.d.ts", VSCODE);
        PsiElement target = resolve(fixture, "chain.js", "const vscode = require('vscode');\nvscode.window.showInformation<caret>Message('a');\n");
        assertNamed(target, "showInformationMessage", "vscode.d.ts");
    }

    @Test
    public void testRequireOfNodeModule(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/fs.d.ts", NODE_FS);
        PsiElement target = resolve(fixture, "fs.js", "const fs = require('fs');\nfs.readFile<caret>Sync('a');\n");
        assertNamed(target, "readFileSync", "fs.d.ts");
    }

    @Test
    public void testNodePrefixReExport(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/fs.d.ts", NODE_FS);
        PsiElement target = resolve(fixture, "nodefs.ts", "import { readFileSync } from 'node:fs';\nreadFile<caret>Sync('a');\n");
        assertNamed(target, "readFileSync", "fs.d.ts");
    }

    /**
     * A member of the class a function of a module returns: {@code fs.createWriteStream()} is a WriteStream.
     */
    @Test
    public void testMemberOfReturnedClass(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/streams.d.ts", NODE_STREAMS);
        PsiElement target = resolve(fixture, "own.js",
            "const fs = require('fs');\nconst output = fs.createWriteStream('a');\noutput.clo<caret>se();\n");
        assertNamed(target, "close", "streams.d.ts");
    }

    /**
     * Inherited from stream.Writable: through the namespace import of node:stream, its export = of an import alias, the
     * export = of stream and the namespace merged with class Stream.
     */
    @Test
    public void testInheritedMemberOfReturnedClass(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/streams.d.ts", NODE_STREAMS);
        PsiElement target = resolve(fixture, "inherited.js",
            "const fs = require('fs');\nconst output = fs.createWriteStream('a');\noutput.destr<caret>oy();\n");
        assertNamed(target, "destroy", "streams.d.ts");
    }

    /**
     * A qualifier without a type (the context VS Code passes to activate): a member of that name of the classes and
     * interfaces of the modules declared by name, by the member index.
     */
    @Test
    public void testMemberOfUntypedQualifier(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/vscode.d.ts", VSCODE);
        PsiElement target = resolve(fixture, "untyped.js", "function activate(context) {\n    return context.globalSt<caret>ate;\n}\n");
        assertNamed(target, "globalState", "vscode.d.ts");
    }

    /**
     * A name of an index signature: env.JAVA_HOME of ProcessEnv extends Dict<string>.
     */
    @Test
    public void testIndexSignatureMember(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/proc.d.ts", """
            declare module "proc" {
                interface Dict<T> {
                    [key: string]: T | undefined;
                }
                interface ProcessEnv extends Dict<string> {}
                export const env: ProcessEnv;
            }
            """);
        PsiElement target = resolve(fixture, "env.js", "const proc = require('proc');\nconst home = proc.env.JAVA_H<caret>OME;\n");
        assertEquals("proc.d.ts", ReadAction.compute(() -> target.getContainingFile().getName()));
    }

    /**
     * A member of a value of type any (what JSON.parse returns), through && and an element: not checked.
     */
    @Test
    public void testMemberOfAny(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/json.d.ts", "declare module \"json\" {\n    export function parse(text: string): any;\n}\n");
        PsiElement target = resolve(fixture, "any.js",
            "const json = require('json');\nconst assets = json.parse('[]');\nconst binary = assets && assets[0] && assets[0].binary;\n"
                + "const archive = binary && binary.pack<caret>age;\n");
        assertEquals("any.js", ReadAction.compute(() -> target.getContainingFile().getName()));
    }

    private static PsiElement resolve(CodeInsightTestFixture fixture, String fileName, String text) throws Exception {
        fixture.configureByText(fileName, text);
        PsiReference reference = fixture.getReferenceAtCaretPositionWithAssertion();
        PsiElement target = ReadAction.compute(reference::resolve);
        assertNotNull(target, "unresolved: " + ReadAction.compute(reference::getCanonicalText));
        return target;
    }

    private static void assertNamed(PsiElement target, String name, String fileName) {
        assertEquals(name, ReadAction.compute(() -> target instanceof PsiNamedElement named ? named.getName() : target.getText()));
        assertEquals(fileName, ReadAction.compute(() -> target.getContainingFile().getName()));
    }
}
