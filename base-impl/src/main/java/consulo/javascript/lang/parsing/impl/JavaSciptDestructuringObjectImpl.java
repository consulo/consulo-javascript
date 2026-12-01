package consulo.javascript.lang.parsing.impl;

import com.intellij.lang.javascript.psi.JSDestructuringObject;
import com.intellij.lang.javascript.psi.JSDestructuringShorthandedProperty;
import com.intellij.lang.javascript.psi.JSElementVisitor;
import com.intellij.lang.javascript.psi.JSVariable;
import com.intellij.lang.javascript.psi.impl.JSElementImpl;
import consulo.annotation.access.RequiredReadAction;
import consulo.language.ast.ASTNode;
import consulo.language.psi.PsiElement;


import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * @author VISTALL
 * @since 2019-12-14
 */
public class JavaSciptDestructuringObjectImpl extends JSElementImpl implements JSDestructuringObject {
    public JavaSciptDestructuringObjectImpl(ASTNode node) {
        super(node);
    }

    @Override
    protected void accept(JSElementVisitor visitor) {
        visitor.visitJSElement(this);
    }

    @Override
    @RequiredReadAction
    public JSVariable[] getVariables() {
        List<JSVariable> variables = new ArrayList<>();
        for (PsiElement child = getFirstChild(); child != null; child = child.getNextSibling()) {
            if (child instanceof JSDestructuringShorthandedProperty property) {
                JSVariable variable = property.getVariable();
                if (variable != null) {
                    variables.add(variable);
                }
            }
            else if (child instanceof JSDestructuringObject nested) {
                Collections.addAll(variables, nested.getVariables());
            }
        }
        return variables.isEmpty() ? JSVariable.EMPTY_ARRAY : variables.toArray(JSVariable[]::new);
    }

    @Override
    public JSDestructuringShorthandedProperty[] getProperties() {
        return findChildrenByClass(JSDestructuringShorthandedProperty.class);
    }
}
