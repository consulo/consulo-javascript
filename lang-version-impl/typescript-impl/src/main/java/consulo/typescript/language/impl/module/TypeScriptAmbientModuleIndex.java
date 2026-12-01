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

package consulo.typescript.language.impl.module;

import consulo.annotation.component.ExtensionImpl;
import consulo.index.io.ID;
import consulo.javascript.index.JavaScriptTextPatternIndex;
import consulo.language.psi.stub.DefaultFileTypeSpecificInputFilter;
import consulo.language.psi.stub.FileBasedIndex;
import consulo.typescript.TypeScriptFileType;

import java.util.regex.Pattern;

/**
 * The TypeScript files declaring modules by name: {@code declare module "fs" { ... }} of {@code @types/node} (a file
 * declares many), {@code declare module 'vscode' { ... }} of {@code @types/vscode}. The key is the module name.
 *
 * @since 2026-12-01
 */
@ExtensionImpl
public class TypeScriptAmbientModuleIndex extends JavaScriptTextPatternIndex {
    public static final ID<String, Void> INDEX_ID = ID.create("typescript.ambient.modules");

    // declare module "fs" { / declare module 'vscode' {
    private static final Pattern DECLARE_MODULE = Pattern.compile("\\bdeclare\\s+module\\s+(['\"])([^'\"\\r\\n]+)\\1");

    public TypeScriptAmbientModuleIndex() {
        super(INDEX_ID, DECLARE_MODULE, 2);
    }

    @Override
    public FileBasedIndex.InputFilter getInputFilter() {
        return new DefaultFileTypeSpecificInputFilter(TypeScriptFileType.INSTANCE);
    }

    @Override
    public int getVersion() {
        return 1;
    }
}
