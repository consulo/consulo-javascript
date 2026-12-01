package com.sixrr.inspectjs.functionmetrics;

import com.intellij.lang.javascript.psi.JSBlockStatement;
import com.intellij.lang.javascript.psi.JSFunction;
import com.sixrr.inspectjs.BaseInspectionVisitor;
import com.sixrr.inspectjs.JSGroupNames;
import com.sixrr.inspectjs.JavaScriptInspection;
import com.sixrr.inspectjs.localize.InspectionJSLocalize;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.language.psi.PsiElement;
import consulo.localize.LocalizeValue;

@ExtensionImpl
public class ThreeNegationsPerFunctionJSInspection extends JavaScriptInspection {
    @Override
    public String getID() {
        return "FunctionWithMoreThanThreeNegationsJS";
    }

    @Override
    public LocalizeValue getDisplayName() {
        return InspectionJSLocalize.functionWithMoreThanThreeNegationsDisplayName();
    }

    @Override
    public LocalizeValue getGroupDisplayName() {
        return JSGroupNames.FUNCTIONMETRICS_GROUP_NAME;
    }

    @Override
    public boolean isEnabledByDefault() {
        return false;
    }

    @RequiredReadAction
    @Override
    public String buildErrorString(Object state, Object... args) {
        JSFunction function = (JSFunction)((PsiElement)args[0]).getParent();
        assert function != null;
        PsiElement lastChild = function.getLastChild();
        NegationCountVisitor visitor = new NegationCountVisitor();
        assert lastChild != null;
        lastChild.accept(visitor);
        int negationCount = visitor.getNegationCount();
        return functionHasIdentifier(function)
            ? InspectionJSLocalize.functionContainsTooManyNegationErrorString(negationCount).get()
            : InspectionJSLocalize.anonymousFunctionContainsTooManyNegationErrorString(negationCount).get();
    }

    @Override
    public BaseInspectionVisitor buildVisitor() {
        return new Visitor();
    }

    private static class Visitor extends BaseInspectionVisitor {
        @Override
        public void visitJSFunctionDeclaration(JSFunction function) {
            NegationCountVisitor visitor = new NegationCountVisitor();
            PsiElement lastChild = function.getLastChild();
            if (!(lastChild instanceof JSBlockStatement)) {
                return;
            }
            lastChild.accept(visitor);
            int negationCount = visitor.getNegationCount();
            if (negationCount <= 3) {
                return;
            }
            registerFunctionError(function);
        }
    }
}
