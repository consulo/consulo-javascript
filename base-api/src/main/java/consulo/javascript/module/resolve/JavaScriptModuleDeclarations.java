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

package consulo.javascript.module.resolve;

import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ComponentScope;
import consulo.annotation.component.ExtensionAPI;
import consulo.language.psi.PsiElement;
import org.jspecify.annotations.Nullable;

/**
 * Modules declared in a file of another module by their name, not files of their own: {@code declare module "fs" { ... }}
 * of {@code @types/node}, {@code declare module 'vscode' { ... }} of {@code @types/vscode}. Asked after the
 * {@link JavaScriptModuleResolver}s (a file of the module wins); their exports are collected by
 * {@link JavaScriptModuleExports#collectDeclarationExports}.
 *
 * @since 2026-12-01
 */
@ExtensionAPI(ComponentScope.APPLICATION)
public interface JavaScriptModuleDeclarations {
    /**
     * @param context an element of the importing file: the scope it sees the declarations in
     * @return the declaration of the module, {@code null} if none is seen
     */
    @RequiredReadAction
    @Nullable
    PsiElement findModule(PsiElement context, String specifier);
}
