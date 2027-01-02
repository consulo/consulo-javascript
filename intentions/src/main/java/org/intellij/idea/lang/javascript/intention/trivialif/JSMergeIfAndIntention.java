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
package org.intellij.idea.lang.javascript.intention.trivialif;

import com.intellij.lang.javascript.psi.JSElement;
import com.intellij.lang.javascript.psi.JSExpression;
import com.intellij.lang.javascript.psi.JSIfStatement;
import com.intellij.lang.javascript.psi.JSStatement;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.intention.localize.JSIntentionLocalize;
import consulo.javascript.language.JavaScriptFileType;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.language.Language;
import consulo.language.editor.intention.IntentionExample;
import consulo.language.psi.PsiElement;
import consulo.language.util.IncorrectOperationException;
import consulo.localize.LocalizeValue;
import org.intellij.idea.lang.javascript.intention.JSElementPredicate;
import org.intellij.idea.lang.javascript.intention.JSIntention;
import org.intellij.idea.lang.javascript.psiutil.ConditionalUtils;
import org.intellij.idea.lang.javascript.psiutil.ErrorUtil;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;
import org.intellij.idea.lang.javascript.psiutil.ParenthesesUtils;

import java.util.List;

@ExtensionImpl
public class JSMergeIfAndIntention extends JSIntention {
    @Override
    public String getId() {
        return "JSMergeIfAndIntention";
    }

    @Override
    public Language getLanguage() {
        return JavaScriptLanguage.INSTANCE;
    }

    @Override
    public LocalizeValue[] getGroupPath() {
        return new LocalizeValue[]{JSIntentionLocalize.intentionGroupControlFlow()};
    }

    @Override
    public LocalizeValue getDescription() {
        return JSIntentionLocalize.intentionJsMergeIfAndDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsMergeIfAndBefore(),
            JSIntentionLocalize.intentionJsMergeIfAndAfter()
        ));
    }

    @Override
    public LocalizeValue getName() {
        return JSIntentionLocalize.trivialifMergeIfAnd();
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new MergeIfAndPredicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        assert (element.getParent() != null);
        assert (element.getParent() instanceof JSIfStatement || element instanceof JSIfStatement);

        JSIfStatement parentStatement = (JSIfStatement)(element.getParent() instanceof JSIfStatement ? element.getParent() : element);
        JSIfStatement childStatement = (JSIfStatement)ConditionalUtils.stripBraces(parentStatement.getThen());
        JSExpression childCondition = childStatement.getCondition();
        JSExpression parentCondition = parentStatement.getCondition();
        String childConditionText = ParenthesesUtils.getParenthesized(childCondition, ParenthesesUtils.AND_PRECENDENCE);
        String parentConditionText = ParenthesesUtils.getParenthesized(parentCondition, ParenthesesUtils.AND_PRECENDENCE);
        JSStatement childThenBranch = childStatement.getThen();
        String statement = "if (" + parentConditionText + " && " + childConditionText + ')' + childThenBranch.getText();

        JSElementFactory.replaceStatement(parentStatement, statement);
    }

    private static class MergeIfAndPredicate implements JSElementPredicate {

        @Override
        public boolean satisfiedBy(PsiElement element) {
            if (!(element instanceof JSElement)) {
                return false;
            }

            PsiElement parent = element.getParent();

            if (!(parent instanceof JSIfStatement)) {
                if (element instanceof JSIfStatement) {
                    parent = element;
                }
                else {
                    return false;
                }
            }

            JSIfStatement ifStatement = (JSIfStatement)parent;

            if (ErrorUtil.containsError(ifStatement)) {
                return false;
            }

            JSStatement thenBranch = ConditionalUtils.stripBraces(ifStatement.getThen());
            JSStatement elseBranch = ConditionalUtils.stripBraces(ifStatement.getElse());

            return elseBranch == null && thenBranch instanceof JSIfStatement childIfStatement && childIfStatement.getElse() == null;
        }
    }
}