/*
 * Copyright 2005-2006 Olivier Descout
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
package org.intellij.idea.lang.javascript.intention.bool;

import com.intellij.lang.javascript.JSTokenTypes;
import com.intellij.lang.javascript.psi.JSBinaryExpression;
import com.intellij.lang.javascript.psi.JSElement;
import com.intellij.lang.javascript.psi.JSExpression;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.intention.localize.JSIntentionLocalize;
import consulo.javascript.language.JavaScriptFileType;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.language.Language;
import consulo.language.ast.IElementType;
import consulo.language.editor.intention.IntentionExample;
import consulo.language.psi.PsiElement;
import consulo.language.util.IncorrectOperationException;
import consulo.localize.LocalizeValue;
import org.intellij.idea.lang.javascript.intention.JSElementPredicate;
import org.intellij.idea.lang.javascript.intention.JSMutablyNamedIntention;
import org.intellij.idea.lang.javascript.psiutil.BoolUtils;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;

import java.util.List;

@ExtensionImpl
public class JSDeMorgansLawIntention extends JSMutablyNamedIntention {
    @Override
    public String getId() {
        return "JSDeMorgansLawIntention";
    }

    @Override
    public Language getLanguage() {
        return JavaScriptLanguage.INSTANCE;
    }

    @Override
    public LocalizeValue[] getGroupPath() {
        return new LocalizeValue[]{JSIntentionLocalize.intentionGroupBoolean()};
    }

    @Override
    public LocalizeValue getDescription() {
        return JSIntentionLocalize.intentionJsDeMorgansLawDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsDeMorgansLawBefore(),
            JSIntentionLocalize.intentionJsDeMorgansLawAfter()
        ));
    }

    @Override
    protected LocalizeValue getBasicText() {
        return JSIntentionLocalize.boolDeMorgansLaw();
    }

    @Override
    @RequiredReadAction
    protected LocalizeValue getTextForElement(PsiElement element) {
        IElementType tokenType = ((JSBinaryExpression)element).getOperationSign();

        return JSTokenTypes.ANDAND.equals(tokenType)
            ? JSIntentionLocalize.boolDeMorgansLawAndToOr()
            : JSIntentionLocalize.boolDeMorgansLawOrToAnd();
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new ConjunctionPredicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        JSBinaryExpression exp = (JSBinaryExpression)element;
        IElementType tokenType = exp.getOperationSign();
        JSElement parent = (JSElement)exp.getParent();

        while (isConjunctionExpression(parent, tokenType)) {
            exp = (JSBinaryExpression)parent;
            assert (exp != null);
            parent = (JSElement)exp.getParent();
        }

        String newExpression = this.convertConjunctionExpression(exp, tokenType);

        JSElementFactory.replaceExpressionWithNegatedExpressionString(exp, newExpression);
    }

    @RequiredReadAction
    private String convertConjunctionExpression(JSBinaryExpression exp, IElementType tokenType) {
        String leftText = this.getOperandText(exp.getLOperand(), tokenType);
        String rightText = this.getOperandText(exp.getROperand(), tokenType);
        String flippedConjunction = tokenType.equals(JSTokenTypes.ANDAND) ? "||" : "&&";

        return leftText + flippedConjunction + rightText;
    }

    @RequiredReadAction
    private String getOperandText(JSExpression operand, IElementType tokenType) {
        return isConjunctionExpression(operand, tokenType)
            ? this.convertConjunctionExpression((JSBinaryExpression)operand, tokenType)
            : BoolUtils.getNegatedExpressionText(operand);
    }

    @RequiredReadAction
    private static boolean isConjunctionExpression(JSElement exp, IElementType conjunctionType) {
        return exp instanceof JSBinaryExpression binaryExpression && binaryExpression.getOperationSign().equals(conjunctionType);
    }
}
