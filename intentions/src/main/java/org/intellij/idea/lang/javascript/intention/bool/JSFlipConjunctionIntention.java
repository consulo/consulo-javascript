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
import org.intellij.idea.lang.javascript.psiutil.BinaryOperatorUtils;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;

import java.util.List;

@ExtensionImpl
public class JSFlipConjunctionIntention extends JSMutablyNamedIntention {
    @Override
    public String getId() {
        return "JSFlipConjunctionIntention";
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
        return JSIntentionLocalize.intentionJsFlipConjunctionDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsFlipConjunctionBefore(),
            JSIntentionLocalize.intentionJsFlipConjunctionAfter()
        ));
    }

    @Override
    protected LocalizeValue getBasicText() {
        return JSIntentionLocalize.boolFlipConjunction();
    }

    @Override
    @RequiredReadAction
    protected LocalizeValue getTextForElement(PsiElement element) {
        JSBinaryExpression binaryExpression = (JSBinaryExpression)element;
        IElementType sign = binaryExpression.getOperationSign();

        return JSIntentionLocalize.boolFlipConjunctionMessage(BinaryOperatorUtils.getOperatorText(sign));
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new ConjunctionPredicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        JSBinaryExpression binaryExpression = (JSBinaryExpression)element;
        JSExpression exp = binaryExpression;

        IElementType sign = binaryExpression.getOperationSign();
        JSElement parent = (JSElement)exp.getParent();

        while (isConjunctionExpression(parent, sign)) {
            exp = (JSExpression)parent;
            assert (exp != null);
            parent = (JSElement)exp.getParent();
        }
        JSElementFactory.replaceExpression(exp, this.flipExpression(exp, sign));
    }

    @RequiredReadAction
    private String flipExpression(JSExpression exp, IElementType conjunctionType) {
        if (isConjunctionExpression(exp, conjunctionType)) {
            JSBinaryExpression andExpression = (JSBinaryExpression)exp;

            return this.flipExpression(andExpression.getROperand(), conjunctionType) + ' ' +
                BinaryOperatorUtils.getOperatorText(conjunctionType) + ' ' +
                this.flipExpression(andExpression.getLOperand(), conjunctionType);
        }
        else {
            return exp.getText();
        }
    }

    @RequiredReadAction
    private static boolean isConjunctionExpression(JSElement expression, IElementType conjunctionType) {
        return expression instanceof JSBinaryExpression binaryExpression && binaryExpression.getOperationSign().equals(conjunctionType);
    }
}
