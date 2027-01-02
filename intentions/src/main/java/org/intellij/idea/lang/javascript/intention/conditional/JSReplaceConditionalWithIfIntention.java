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
package org.intellij.idea.lang.javascript.intention.conditional;

import com.intellij.lang.javascript.psi.JSConditionalExpression;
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

import java.util.List;

@ExtensionImpl
public class JSReplaceConditionalWithIfIntention extends JSIntention {
    @Override
    public String getId() {
        return "JSReplaceConditionalWithIfIntention";
    }

    @Override
    public Language getLanguage() {
        return JavaScriptLanguage.INSTANCE;
    }

    @Override
    public LocalizeValue[] getGroupPath() {
        return new LocalizeValue[]{JSIntentionLocalize.intentionGroupConditional()};
    }

    @Override
    public LocalizeValue getDescription() {
        return JSIntentionLocalize.intentionJsReplaceConditionalWithIfDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsReplaceConditionalWithIfBefore(),
            JSIntentionLocalize.intentionJsReplaceConditionalWithIfAfter()
        ));
    }

    @Override
    public LocalizeValue getName() {
        return JSIntentionLocalize.conditionalReplaceConditionalWithIf();
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new ReplaceConditionalWithIfPredicate();
    }

    @Override
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        assert (element instanceof JSConditionalExpression);
        ConditionalUtils.replaceConditionalWithIf((JSConditionalExpression)element);
    }

    private static class ReplaceConditionalWithIfPredicate implements JSElementPredicate {
        @Override
        public boolean satisfiedBy(PsiElement element) {
            return (element instanceof JSConditionalExpression);
        }
    }
}
