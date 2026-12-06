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
import consulo.language.psi.PsiFile;
import consulo.language.psi.PsiNamedElement;
import consulo.language.psi.PsiReference;
import consulo.language.psi.ResolveResult;
import consulo.language.psi.PsiPolyVariantReference;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

import java.util.List;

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

    // the globals of @types/node: declared in a global block of a module declared by name
    private static final String NODE_GLOBALS = """
        declare module "url" {
            class URL {
                constructor(input: string);
                readonly host: string;
            }
            import { URL as _URL } from "url";
            global {
                interface URL extends _URL {}
                var URL: typeof globalThis extends {
                    onmessage: any;
                    URL: infer T;
                } ? T
                    : typeof _URL;
            }
        }
        declare module "process" {
            global {
                var process: NodeJS.Process;
                namespace NodeJS {
                    interface Process {
                        readonly platform: string;
                    }
                }
            }
            export = process;
        }
        """;

    /**
     * A global of a global block of a module declared by name: process of @types/node.
     */
    @Test
    public void testGlobalOfModuleGlobalBlock(CodeInsightTestFixture fixture) throws Exception {
        addLibrary(fixture, NODE_GLOBALS);
        assertNamed(resolve(fixture, "global.js", "const p = proc<caret>ess.platform;\n"), "process", "globals.d.ts");
        assertNamed(resolve(fixture, "member.js", "const p = process.platfo<caret>rm;\n"), "platform", "globals.d.ts");
    }

    /**
     * new URL() of the global URL of @types/node: the class of the module through the global interface.
     */
    @Test
    public void testConstructedGlobalOfModule(CodeInsightTestFixture fixture) throws Exception {
        addLibrary(fixture, NODE_GLOBALS);
        PsiElement url = resolve(fixture, "url.js", "const u = new U<caret>RL('a');\n");
        assertEquals("globals.d.ts", ReadAction.compute(() -> url.getContainingFile().getName()));
        assertNamed(resolve(fixture, "host.js", "const h = new URL('a').ho<caret>st;\n"), "host", "globals.d.ts");
    }

    /**
     * function setTimeout merged with namespace setTimeout { __promisify__ } of the timers of @types/node: the function.
     */
    @Test
    public void testFunctionMergedWithNamespace(CodeInsightTestFixture fixture) throws Exception {
        addLibrary(fixture, """
            declare module "timers" {
                global {
                    function setTimeout(callback: () => void, ms?: number): number;
                    namespace setTimeout {
                        const __promisify__: number;
                    }
                }
            }
            """);
        PsiElement target = resolve(fixture, "timer.js", "const t = setTim<caret>eout(() => {}, 1);\n");
        assertEquals(true, ReadAction.compute(() -> target instanceof com.intellij.lang.javascript.psi.JSFunction), String.valueOf(target));
    }

    /**
     * The declaration file as a library of the module (its directory a root of the declarations), like @types/node of the
     * Node.js bundle: the globals of the JavaScript resolve are the ones of the libraries
     */
    private static void addLibrary(CodeInsightTestFixture fixture, String text) throws Exception {
        PsiFile file = fixture.addFileToProject("library/globals.d.ts", text);
        String url = ReadAction.compute(() -> file.getVirtualFile().getParent().getUrl());
        WebModules.setDeclarations(fixture.getModule(), "library", List.of(url));
    }

    /**
     * export = of a typed value: const path: path.PlatformPath; export = path - path.join of PlatformPath.
     */
    @Test
    public void testMemberOfExportedTypedValue(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/path.d.ts", """
            declare module "path" {
                namespace path {
                    interface PlatformPath {
                        join(...paths: string[]): string;
                        readonly sep: "\\\\" | "/";
                    }
                }
                const path: path.PlatformPath;
                export = path;
            }
            """);
        assertNamed(resolve(fixture, "path.js", "const path = require('path');\nconst p = path.jo<caret>in('a', 'b');\n"), "join", "path.d.ts");
    }

    /**
     * A member of an enum of a module: vscode.ProgressLocation.Notification.
     */
    @Test
    public void testEnumMemberOfModule(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/enum.d.ts", """
            declare module 'vscode' {
                export enum ProgressLocation {
                    SourceControl = 1,
                    Notification = 15
                }
            }
            """);
        assertNamed(resolve(fixture, "enum.js", "const vscode = require('vscode');\nconst l = vscode.ProgressLocation.Notifi<caret>cation;\n"),
            "Notification", "enum.d.ts");
    }

    /**
     * A property typed by a class imported from a module re-exported by another name (child.stderr.on of @types/node:
     * import { Readable } from "node:stream" - export = stream of "stream", the class of its namespace Stream).
     */
    @Test
    public void testMemberOfImportedReexportedClass(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/stream.d.ts", """
            declare module "stream" {
                class Stream {
                    pipe(): void;
                }
                namespace Stream {
                    class Readable extends Stream {
                        on(event: string, listener: (...args: any[]) => void): this;
                    }
                }
                export = Stream;
            }
            declare module "node:stream" {
                import stream = require("stream");
                export = stream;
            }
            """);
        fixture.addFileToProject(SRC + "types/child.d.ts", """
            declare module "child_process" {
                import { Readable } from "node:stream";
                interface ChildProcess {
                    stderr: Readable | null;
                }
                function spawn(command: string): ChildProcess;
            }
            """);
        assertNamed(resolve(fixture, "child.js", "const cp = require('child_process');\nconst child = cp.spawn('a');\n"
            + "child.stderr.o<caret>n('data', data => data);\n"), "on", "stream.d.ts");
    }

    /**
     * The value of a call of a callable interface: token.onCancellationRequested(listener) of Event<T> - a Disposable.
     */
    @Test
    public void testCallOfCallableInterface(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/events.d.ts", """
            declare module 'vscode' {
                export class Disposable {
                    dispose(): any;
                }
                export interface Event<T> {
                    (listener: (e: T) => any, thisArgs?: any): Disposable;
                }
                export interface CancellationToken {
                    onCancellationRequested: Event<any>;
                }
                export namespace window {
                    export function token(): CancellationToken;
                }
            }
            """);
        assertNamed(resolve(fixture, "event.js", "const vscode = require('vscode');\nconst token = vscode.window.token();\n"
            + "const cancel = token.onCancellationRequested(() => {});\ncancel.dis<caret>pose();\n"), "dispose", "events.d.ts");
    }

    /**
     * A chain of fluent calls: the method returns this - stream.on(...).on(...) of the class of the stream.
     */
    @Test
    public void testChainOfMethodsReturningThis(CodeInsightTestFixture fixture) throws Exception {
        fixture.addFileToProject(SRC + "types/fs.d.ts", """
            declare module "fs" {
                class ReadStream {
                    on(event: "close", listener: () => void): this;
                    on(event: string, listener: (...args: any[]) => void): this;
                    close(): void;
                }
                function createReadStream(path: string): ReadStream;
            }
            """);
        String text = "const fs = require('fs');\nfs.createReadStream('f').on('data', data => data).on('error', e => e).%s;\n";
        // the overloads of on: the first of the targets
        fixture.configureByText("chain.js", text.formatted("o<caret>n('end', () => {})"));
        PsiReference reference = fixture.getReferenceAtCaretPositionWithAssertion();
        ResolveResult[] results = ReadAction.compute(() -> ((PsiPolyVariantReference) reference).multiResolve(false));
        assertEquals(2, results.length);
        assertNamed(results[0].getElement(), "on", "fs.d.ts");
        assertNamed(resolve(fixture, "chain2.js", text.formatted("clo<caret>se()")), "close", "fs.d.ts");
    }

    /**
     * A member of the value a function of JavaScript returns: padded.readUInt32BE of const padded = pad4(buffer) - a
     * function returning buffer or Buffer.concat(...), a Buffer of the declarations.
     */
    @Test
    public void testMemberOfValueReturnedByJavaScriptFunction(CodeInsightTestFixture fixture) throws Exception {
        addLibrary(fixture, """
            declare class Buffer {
                static concat(list: Buffer[]): Buffer;
                readUInt32BE(offset: number): number;
            }
            """);
        assertNamed(resolve(fixture, "pad.js", "function pad4(buffer) {\n  return buffer.length ? buffer : Buffer.concat([buffer]);\n}\n"
            + "const padded = pad4(null);\nconst sum = padded.readUI<caret>nt32BE(0);\n"), "readUInt32BE", "globals.d.ts");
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
