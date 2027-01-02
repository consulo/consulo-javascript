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
import org.intellij.idea.lang.javascript.psiutil.ErrorUtil;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;

import java.util.List;

@ExtensionImpl
public class JSSplitElseIfIntention extends JSIntention {
    @Override
    public String getId() {
        return "JSSplitElseIfIntention";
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
        return JSIntentionLocalize.intentionJsSplitElseIfDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsSplitElseIfBefore(),
            JSIntentionLocalize.intentionJsSplitElseIfAfter()
        ));
    }

    @Override
    public LocalizeValue getName() {
        return JSIntentionLocalize.trivialifSplitElseIf();
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new SplitElseIfPredicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        JSIfStatement parentStatement = (JSIfStatement)element.getParent();

        assert (parentStatement != null);

        JSStatement elseBranch = parentStatement.getElse();
        String newStatement = '{' + elseBranch.getText() + '}';

        JSElementFactory.replaceStatement(elseBranch, newStatement);
    }

    private static class SplitElseIfPredicate implements JSElementPredicate {
        @Override
        public boolean satisfiedBy(PsiElement element) {
            PsiElement parent = element.getParent();

            if (!(parent instanceof JSIfStatement)) {
                return false;
            }

            JSIfStatement ifStatement = (JSIfStatement)parent;

            if (ErrorUtil.containsError(ifStatement)) {
                return false;
            }
            JSStatement thenBranch = ifStatement.getThen();
            JSStatement elseBranch = ifStatement.getElse();

            return thenBranch != null && elseBranch != null && elseBranch instanceof JSIfStatement;
        }
    }
}