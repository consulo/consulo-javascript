package com.sixrr.inspectjs.confusing;

import com.intellij.lang.javascript.psi.JSFunction;
import com.intellij.lang.javascript.psi.JSFunctionExpression;
import com.sixrr.inspectjs.BaseInspectionVisitor;
import com.sixrr.inspectjs.JSGroupNames;
import com.sixrr.inspectjs.JavaScriptInspection;
import com.sixrr.inspectjs.localize.InspectionJSLocalize;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.language.editor.inspection.InspectionToolState;
import consulo.language.psi.PsiElement;
import consulo.language.psi.util.PsiTreeUtil;
import consulo.localize.LocalizeValue;
import org.jspecify.annotations.Nullable;

@ExtensionImpl
public class NestedFunctionJSInspection extends JavaScriptInspection {
    @Override
    public boolean isEnabledByDefault() {
        return false;
    }

    @Override
    public LocalizeValue getDisplayName() {
        return InspectionJSLocalize.nestedFunctionDisplayName();
    }

    @Override
    public LocalizeValue getGroupDisplayName() {
        return JSGroupNames.CONFUSING_GROUP_NAME;
    }

    @Nullable
    @Override
    @RequiredReadAction
    protected String buildErrorString(Object state, Object... args) {
        JSFunction function = (JSFunction)((PsiElement)args[0]).getParent();
        if (functionHasIdentifier(function)) {
            return InspectionJSLocalize.nestedFunctionErrorString().get();
        }
        return InspectionJSLocalize.nestedAnonymousFunctionErrorString().get();
    }

    @Override
    public InspectionToolState<?> createStateProvider() {
        return new NestedFunctionJSInspectionState();
    }

    @Override
    public BaseInspectionVisitor buildVisitor() {
        return new Visitor();
    }

    private class Visitor extends BaseInspectionVisitor<NestedFunctionJSInspectionState> {
        @Override
        public void visitJSFunctionDeclaration(JSFunction function) {
            super.visitJSFunctionDeclaration(function);
            if (!myState.m_includeAnonymousFunctions && function.getName() == null) {
                return;
            }
            JSFunction containingFunction = PsiTreeUtil.getParentOfType(function, JSFunction.class, true);
            if (containingFunction == null) {
                return;
            }
            registerFunctionError(function);
        }

        @Override
        public void visitJSFunctionExpression(JSFunctionExpression node) {
            visitJSFunctionDeclaration(node.getFunction());
        }
    }
}
