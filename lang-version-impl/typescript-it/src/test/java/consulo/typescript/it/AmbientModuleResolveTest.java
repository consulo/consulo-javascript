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
