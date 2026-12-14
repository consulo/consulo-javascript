/*
 * Copyright 2000-2005 JetBrains s.r.o.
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

package com.intellij.lang.javascript.impl.findUsages;

import consulo.util.concurrent.coroutine.Coroutine;
import consulo.navigation.NavigationResult;
import consulo.navigation.NavigationRequest;
import consulo.navigation.NavigateOptions;
import consulo.navigation.Navigatable;
import com.intellij.lang.javascript.psi.JSNamedElement;
import consulo.annotation.access.RequiredReadAction;
import consulo.dataContext.DataSink;
import consulo.dataContext.UiDataProvider;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.language.editor.LangDataKeys;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiNamedElement;
import consulo.language.psi.SmartPointerManager;
import consulo.language.psi.SmartPsiElementPointer;
import consulo.language.psi.util.PsiTreeUtil;
import consulo.navigation.NavigationItem;
import consulo.project.Project;
import consulo.ui.image.Image;
import consulo.usage.Usage;
import consulo.usage.UsageGroup;
import consulo.usage.UsageInfo;
import consulo.usage.UsageView;
import consulo.usage.rule.FileStructureGroupRuleProvider;
import consulo.usage.rule.PsiElementUsage;
import consulo.usage.rule.UsageGroupingRule;
import consulo.util.lang.Comparing;
import consulo.virtualFileSystem.status.FileStatus;
import consulo.virtualFileSystem.status.FileStatusManager;
import org.jspecify.annotations.Nullable;

/**
 * @author Maxim.Mossienko
 */
abstract class JavaScriptGroupRuleProviderBase<T extends JSNamedElement> implements FileStructureGroupRuleProvider {
    @Nullable
    @Override
    public UsageGroupingRule getUsageGroupingRule(Project project) {
        return new UsageGroupingRule() {
            @Nullable
            @Override
            @RequiredReadAction
            @SuppressWarnings("unchecked")
            public UsageGroup groupUsage(Usage usage) {
                if (usage instanceof PsiElementUsage elementUsage) {
                    PsiElement psiElement = elementUsage.getElement();

                    if (!psiElement.getLanguage().isKindOf(JavaScriptLanguage.INSTANCE)) {
                        return null;
                    }
                    JSNamedElement element = PsiTreeUtil.getParentOfType(psiElement, getUsageClass());

                    if (isAcceptableElement(element)) {
                        return createUsageGroup((T) element);
                    }
                }
                return null;
            }
        };
    }

    protected boolean isAcceptableElement(JSNamedElement element) {
        return element != null;
    }

    protected abstract Class<? extends JSNamedElement> getUsageClass();

    protected abstract UsageGroup createUsageGroup(T t);

    /**
     * @author Maxim.Mossienko
     */
    abstract static class PsiNamedElementUsageGroupBase<T extends PsiNamedElement & NavigationItem>
        implements UsageGroup, UiDataProvider {

        private SmartPsiElementPointer myElementPointer;
        private String myName;
        private Image myIcon;

        PsiNamedElementUsageGroupBase(T element, Image icon) {
            myIcon = icon;

            myName = element.getName();
            if (myName == null) {
                myName = "<anonymous>";
            }
            myElementPointer = SmartPointerManager.getInstance(element.getProject()).createSmartPsiElementPointer(element);
        }

        @Override
        public Image getIcon() {
            return myIcon;
        }

        public T getElement() {
            return (T) myElementPointer.getElement();
        }

        @Override
        public String getText(UsageView view) {
            return myName;
        }

        @Override
        public FileStatus getFileStatus() {
            return isValid() ? FileStatusManager.getInstance(getElement().getProject())
                .getStatus(getElement().getContainingFile().getVirtualFile()) : null;
        }

        @Override
        public boolean isValid() {
            T element = getElement();
            return element != null && element.isValid();
        }

        @Override
        public Coroutine<NavigationRequest, NavigationResult> navigateAsync() {
            return Navigatable.navigationTo(request -> isValid() ? getElement() : null);
        }

        @Override
        @RequiredReadAction
        public NavigateOptions calcNavigateOptions() {
            return NavigateOptions.of(isValid());
        }

        @Override
        public void update() {
        }

        @Override
        public int compareTo(UsageGroup o) {
            return myName.compareTo(((PsiNamedElementUsageGroupBase) o).myName);
        }

        @Override
        public boolean equals(Object obj) {
            if (obj instanceof PsiNamedElementUsageGroupBase group) {
                if (isValid() && group.isValid()) {
                    return getElement().getManager().areElementsEquivalent(getElement(), group.getElement());
                }
                return Comparing.equal(myName, group.myName);
            }
            return false;
        }

        @Override
        public int hashCode() {
            return myName.hashCode();
        }

        @Override
        public void uiDataSnapshot(DataSink sink) {
            sink.lazy(LangDataKeys.PSI_ELEMENT, this::getElement);
            sink.lazy(UsageView.USAGE_INFO_KEY, () -> {
                T element = getElement();
                return element == null ? null : new UsageInfo(element);
            });
        }
    }
}