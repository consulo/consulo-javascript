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

import com.intellij.lang.javascript.JSTokenTypes;
import com.intellij.lang.javascript.psi.JSBinaryExpression;
import com.intellij.lang.javascript.psi.JSCallExpression;
import com.intellij.lang.javascript.psi.JSClass;
import com.intellij.lang.javascript.psi.JSExpression;
import com.intellij.lang.javascript.psi.JSFunction;
import com.intellij.lang.javascript.psi.JSIndexedPropertyAccessExpression;
import com.intellij.lang.javascript.psi.JSParenthesizedExpression;
import com.intellij.lang.javascript.psi.JSReferenceExpression;
import com.intellij.lang.javascript.psi.JSReferenceList;
import com.intellij.lang.javascript.psi.ecmal4.JSReferenceListMember;
import com.intellij.lang.javascript.psi.JSVariable;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.psi.resolve.JavaScriptTypeMembers;
import consulo.language.ast.ASTNode;
import consulo.language.ast.IElementType;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiReference;
import consulo.language.psi.ResolveResult;
import consulo.typescript.language.TypeScriptLanguage;
import consulo.typescript.language.impl.psi.TypeScriptResolveUtil;
import consulo.typescript.language.psi.TypeScriptTypes;
import org.jspecify.annotations.Nullable;

import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * The members of the class a JavaScript qualifier has by a TypeScript declaration: what a function of a declaration
 * file returns ({@code fs.createWriteStream(file)} - WriteStream), what a class of one constructs - with the members it
 * inherits ({@code destroy()} of stream.Writable), else its index signature ({@code process.env.JAVA_HOME} of
 * {@code [key: string]: string | undefined}). A value of type {@code any} ({@code JSON.parse}) has any member.
 *
 * @since 2026-12-01
 */
@ExtensionImpl
public class TypeScriptTypeMembers implements JavaScriptTypeMembers {
    private static final String ANY = "any";

    @Override
    @RequiredReadAction
    public List<PsiElement> findMembers(JSExpression qualifier, String name) {
        JSClass jsClass = evaluateClass(qualifier);
        // a class of TypeScript only: the types of JavaScript are its own resolve
        if (jsClass == null || jsClass.getLanguage() != TypeScriptLanguage.INSTANCE) {
            return List.of();
        }
        List<PsiElement> members = TypeScriptResolveUtil.findMembers(jsClass, name);
        if (!members.isEmpty()) {
            return members;
        }
        PsiElement indexSignature = findIndexSignature(jsClass, new HashSet<>());
        return indexSignature != null ? List.of(indexSignature) : List.of();
    }

    /**
     * The class of the qualifier: of the first target of a reference that has one - a global of a JavaScript stub and
     * of a declaration file (process of nodejs_global_stubs.js and of @types/node) has no single target
     */
    @RequiredReadAction
    private static @Nullable JSClass evaluateClass(JSExpression qualifier) {
        if (qualifier instanceof JSReferenceExpression reference) {
            for (ResolveResult result : reference.multiResolve(false)) {
                PsiElement target = result.getElement();
                if (target != null && !(target instanceof JSClass)) {
                    JSClass jsClass = TypeScriptResolveUtil.evaluateClass(target, new HashSet<>());
                    if (jsClass != null && jsClass.getLanguage() == TypeScriptLanguage.INSTANCE) {
                        return jsClass;
                    }
                }
            }
        }
        return TypeScriptResolveUtil.evaluateClass(qualifier, new HashSet<>());
    }

    @Override
    @RequiredReadAction
    public boolean isDynamic(JSExpression qualifier) {
        return isAny(qualifier, new HashSet<>());
    }

    /**
     * {@code [key: string]: T} of the class or of the types it extends ({@code ProcessEnv extends Dict<string>})
     */
    @RequiredReadAction
    private static @Nullable PsiElement findIndexSignature(JSClass jsClass, Set<JSClass> visited) {
        if (!visited.add(jsClass)) {
            return null;
        }
        ASTNode node = jsClass.getNode();
        ASTNode body = node.findChildByType(TypeScriptTypes.CLASS_BODY);
        ASTNode signature = (body != null ? body : node).findChildByType(TypeScriptTypes.INDEX_SIGNATURE_MEMBER);
        if (signature != null) {
            return signature.getPsi();
        }
        JSReferenceList extendsList = jsClass.getExtendsList();
        for (JSReferenceListMember member : extendsList == null ? new JSReferenceListMember[0] : extendsList.getMembers()) {
            if (member instanceof PsiReference reference && reference.resolve() instanceof JSClass superClass) {
                PsiElement inherited = findIndexSignature(superClass, visited);
                if (inherited != null) {
                    return inherited;
                }
            }
        }
        return null;
    }

    /**
     * Whether the value comes from a declaration typed {@code any}: a call of a function returning it, a member or an
     * element of such a value, a variable initialized by one, the right operand of {@code &&} / {@code ||}
     */
    @RequiredReadAction
    private static boolean isAny(@Nullable PsiElement element, Set<PsiElement> visited) {
        if (element == null || !visited.add(element)) {
            return false;
        }
        if (element instanceof JSParenthesizedExpression parenthesized) {
            return isAny(parenthesized.getInnerExpression(), visited);
        }
        if (element instanceof JSBinaryExpression binary) {
            IElementType sign = binary.getOperationSign();
            return (sign == JSTokenTypes.ANDAND || sign == JSTokenTypes.OROR) && isAny(binary.getROperand(), visited);
        }
        if (element instanceof JSIndexedPropertyAccessExpression indexed) {
            return isAny(indexed.getQualifier(), visited);
        }
        if (element instanceof JSCallExpression call) {
            if (!(call.getMethodExpression() instanceof JSReferenceExpression method)) {
                return false;
            }
            for (ResolveResult result : method.multiResolve(false)) {
                if (result.getElement() instanceof JSFunction function && function.getLanguage() == TypeScriptLanguage.INSTANCE
                    && ANY.equals(function.getReturnTypeString())) {
                    return true;
                }
            }
            return isAny(method.getQualifier(), visited);
        }
        if (element instanceof JSReferenceExpression reference) {
            // a member of an any is an any
            if (isAny(reference.getQualifier(), visited)) {
                return true;
            }
            PsiElement target = reference.resolve();
            return target instanceof JSVariable && isAny(target, visited);
        }
        if (element instanceof JSVariable variable) {
            if (variable.getLanguage() == TypeScriptLanguage.INSTANCE && ANY.equals(TypeScriptResolveUtil.getTypeAnnotationText(variable))) {
                return true;
            }
            return isAny(variable.getInitializer(), visited);
        }
        return false;
    }
}
