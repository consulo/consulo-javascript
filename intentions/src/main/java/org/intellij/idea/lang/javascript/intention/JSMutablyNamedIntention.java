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
import consulo.language.editor.intention.IntentionContext;
import consulo.language.psi.PsiElement;
import consulo.localize.LocalizeValue;
import org.jspecify.annotations.Nullable;

public abstract class JSMutablyNamedIntention extends JSIntention {
    private LocalizeValue myText = LocalizeValue.empty();

    protected abstract LocalizeValue getTextForElement(PsiElement element);

    @Override
    public LocalizeValue getName() {
        return myText.orIfEmpty(getBasicText());
    }

    protected abstract LocalizeValue getBasicText();

    @Override
    @RequiredReadAction
    protected @Nullable LocalizeValue getFixName(IntentionContext context, PsiElement node) {
        PsiElement element = findMatchingElement(node);
        if (element != null) {
            myText = getTextForElement(element);
            return getName();
        }
        else {
            return null;
        }
    }
}
