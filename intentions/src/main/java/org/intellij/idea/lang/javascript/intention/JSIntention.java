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
package org.intellij.idea.lang.javascript.intention;

import consulo.annotation.access.RequiredReadAction;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.language.Language;
import consulo.language.editor.intention.ElementIntentionTool;
import consulo.language.editor.intention.IntentionContext;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiFile;
import consulo.language.util.IncorrectOperationException;
import consulo.localize.LocalizeValue;
import consulo.xml.language.psi.XmlElement;
import org.jspecify.annotations.Nullable;

public abstract class JSIntention extends ElementIntentionTool {
    private final JSElementPredicate predicate;

    protected JSIntention() {
        this.predicate = this.getElementPredicate();
    }

    @Override
    protected void applyFix(IntentionContext context, PsiElement element) {
        PsiElement matchingElement = findMatchingElement(element);
        if (matchingElement == null) {
            return;
        }
        processIntention(matchingElement);
    }

    protected abstract void processIntention(PsiElement element) throws IncorrectOperationException;

    protected abstract JSElementPredicate getElementPredicate();

    @Nullable
    protected PsiElement findMatchingElement(@Nullable PsiElement element) {
        if (element == null || element instanceof PsiFile) {
            return null;
        }

        Language language = element.getLanguage();
        if (language != Language.ANY && language != JavaScriptLanguage.INSTANCE) {
            return null;
        }

        while (element != null) {
            if (this.predicate.satisfiedBy(element)) {
                return element;
            }
            element = element.getParent();
            if (element instanceof PsiFile || element instanceof XmlElement) {
                break;
            }
        }
        return null;
    }

    @Override
    @RequiredReadAction
    protected @Nullable LocalizeValue getFixName(IntentionContext context, PsiElement element) {
        return element != null && findMatchingElement(element) != null ? getName() : null;
    }

    @Override
    public boolean startInWriteAction() {
        return true;
    }

    @Override
    public abstract LocalizeValue getName();
}
