package com.intellij.lang.javascript.psi.impl;

import consulo.language.ast.ASTNode;
import com.intellij.lang.javascript.JSElementTypes;
import com.intellij.lang.javascript.JSTokenTypes;
import com.intellij.lang.javascript.psi.JSAttributeList;
import com.intellij.lang.javascript.psi.JSFunctionProperty;
import com.intellij.lang.javascript.psi.JSParameter;
import com.intellij.lang.javascript.psi.JSParameterList;
import com.intellij.lang.javascript.psi.resolve.JSResolveUtil;
import com.intellij.lang.javascript.psi.JSSourceElement;
import consulo.annotation.access.RequiredReadAction;
import consulo.language.psi.PsiElement;
import consulo.language.psi.resolve.PsiScopeProcessor;
import consulo.language.psi.resolve.ResolveState;
import consulo.javascript.language.psi.JavaScriptType;
import consulo.javascript.language.psi.JavaScriptTypeElement;

import org.jspecify.annotations.Nullable;

/**
 * @author VISTALL
 * @since 2021-12-19
 */
public class JSFunctionPropertyImpl extends JSPropertyImpl implements JSFunctionProperty {
    public JSFunctionPropertyImpl(ASTNode node) {
        super(node);
    }

    /**
     * Seen from its body, a method of an object literal ({@code async provide(document, position) { ... }}) declares
     * its parameters and the declarations of the body, like a function
     */
    @Override
    @RequiredReadAction
    public boolean processDeclarations(PsiScopeProcessor processor, ResolveState state, PsiElement lastParent, PsiElement place) {
        if (lastParent != null && lastParent.getParent() == this) {
            JSParameterList parameterList = getParameterList();
            if (parameterList != null) {
                for (JSParameter parameter : parameterList.getParameters()) {
                    if (!parameter.processDeclarations(processor, state, lastParent, place)) {
                        return false;
                    }
                }
            }
            boolean result = JSResolveUtil.processDeclarationsInScope(this, processor, state, lastParent, place);
            if (result) {
                processor.handleEvent(PsiScopeProcessor.Event.SET_DECLARATION_HOLDER, this);
            }
            return result;
        }
        return super.processDeclarations(processor, state, lastParent, place);
    }

    @RequiredReadAction
    @Override
    public boolean isGetProperty() {
        return findChildByType(JSTokenTypes.GET_KEYWORD) != null;
    }

    @RequiredReadAction
    @Override
    public boolean isSetProperty() {
        return findChildByType(JSTokenTypes.SET_KEYWORD) != null;
    }

    @RequiredReadAction
    @Nullable
    @Override
    public JSParameterList getParameterList() {
        return (JSParameterList)findChildByType(JSElementTypes.PARAMETER_LIST);
    }

    @Override
    @RequiredReadAction
    public JSSourceElement[] getBody() {
        ASTNode[] children = getNode().getChildren(JSElementTypes.SOURCE_ELEMENTS);
        if (children.length == 0) {
            return JSSourceElement.EMPTY_ARRAY;
        }
        JSSourceElement[] result = new JSSourceElement[children.length];
        for (int i = 0; i < children.length; i++) {
            result[i] = (JSSourceElement)children[i].getPsi();
        }
        return result;
    }

    @Override
    public JavaScriptType getReturnType() {
        return JavaScriptType.UNKNOWN;
    }

    @Override
    public String getReturnTypeString() {
        return null;
    }

    @Nullable
    @Override
    public JavaScriptTypeElement getReturnTypeElement() {
        return null;
    }

    @Override
    public boolean isDeprecated() {
        return false;
    }

    @Nullable
    @Override
    public JSAttributeList getAttributeList() {
        return null;
    }

    @Override
    @RequiredReadAction
    public String getQualifiedName() {
        return null;
    }
}
