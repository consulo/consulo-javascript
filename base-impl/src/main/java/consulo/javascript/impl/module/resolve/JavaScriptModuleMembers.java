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

package consulo.javascript.impl.module.resolve;

import com.intellij.lang.javascript.psi.JSCallExpression;
import com.intellij.lang.javascript.psi.JSExpression;
import com.intellij.lang.javascript.psi.JSLiteralExpression;
import com.intellij.lang.javascript.psi.JSParenthesizedExpression;
import com.intellij.lang.javascript.psi.JSReferenceExpression;
import com.intellij.lang.javascript.psi.JSVariable;
import consulo.annotation.access.RequiredReadAction;
import consulo.javascript.lang.JavaScriptTokenSets;
import consulo.javascript.module.resolve.JavaScriptModuleExports;
import consulo.javascript.module.resolve.JavaScriptModuleRequest;
import consulo.javascript.module.resolve.JavaScriptModuleResolution;
import consulo.language.psi.PsiElement;
import org.jspecify.annotations.Nullable;

import java.util.List;

/**
 * The members of a module in JavaScript, by the qualifier naming it: {@code vscode.window} of
 * {@code const vscode = require('vscode')}, {@code m.helper} of {@code import * as m from './m'}, and on through the
 * namespaces of a declaration file ({@code vscode.window.showInformationMessage}).
 *
 * @since 2026-12-01
 */
public final class JavaScriptModuleMembers {
    private static final String REQUIRE = "require";

    private JavaScriptModuleMembers() {
    }

    /**
     * The members of the module the qualifier names, of that name; empty when the qualifier is not a module
     */
    @RequiredReadAction
    public static List<PsiElement> findMembers(JSReferenceExpression qualifier, String name) {
        PsiElement module = findModule(qualifier);
        return module == null ? List.of() : JavaScriptModuleExports.findModuleExports(module, name);
    }

    /**
     * The module the reference names: the file of a namespace import, the module of a variable initialized by
     * {@code require('x')}, a module or a namespace declared in a declaration file
     */
    @RequiredReadAction
    public static @Nullable PsiElement findModule(JSReferenceExpression reference) {
        PsiElement target = reference.resolve();
        if (target instanceof JSVariable variable) {
            String specifier = getRequireSpecifier(variable.getInitializer());
            return specifier == null ? null : JavaScriptModuleResolution.resolveModule(variable, specifier, JavaScriptModuleRequest.Kind.REQUIRE);
        }
        return target != null && JavaScriptModuleExports.isModule(target) ? target : null;
    }

    /**
     * {@code fs} of {@code require('fs')}, of {@code (require('fs'))}
     */
    @RequiredReadAction
    public static @Nullable String getRequireSpecifier(@Nullable JSExpression expression) {
        JSExpression current = expression;
        while (current instanceof JSParenthesizedExpression parenthesized) {
            current = parenthesized.getInnerExpression();
        }
        if (!(current instanceof JSCallExpression call)
            || !(call.getMethodExpression() instanceof JSReferenceExpression method)
            || method.getQualifier() != null
            || !REQUIRE.equals(method.getReferencedName())) {
            return null;
        }
        JSExpression[] arguments = call.getArguments();
        if (arguments.length == 0 || !(arguments[0] instanceof JSLiteralExpression literal)) {
            return null;
        }
        PsiElement token = literal.getFirstChild();
        if (token == null || !JavaScriptTokenSets.STRING_LITERALS.contains(token.getNode().getElementType())) {
            return null;
        }
        String text = literal.getText();
        return text.length() > 2 ? text.substring(1, text.length() - 1) : null;
    }
}
