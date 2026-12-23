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

package com.intellij.lang.javascript.impl.refactoring.introduceVariable;

import com.intellij.lang.javascript.JSTokenTypes;
import com.intellij.lang.javascript.impl.refactoring.JSBaseIntroduceDialog;
import com.intellij.lang.javascript.impl.refactoring.JSBaseIntroduceHandler;
import com.intellij.lang.javascript.psi.JSExpression;
import com.intellij.lang.javascript.psi.JSStatement;
import com.intellij.lang.javascript.psi.JSVarStatement;
import com.intellij.lang.javascript.psi.JSVariable;
import com.intellij.lang.javascript.psi.impl.JSChangeUtil;
import consulo.annotation.access.RequiredReadAction;
import consulo.application.Application;
import consulo.codeEditor.Editor;
import consulo.document.util.TextRange;
import consulo.javascript.localize.JavaScriptLocalize;
import consulo.language.ast.ASTNode;
import consulo.language.ast.TokenSet;
import consulo.language.editor.WriteCommandAction;
import consulo.language.editor.refactoring.NamesValidator;
import consulo.language.editor.refactoring.introduce.inplace.InplaceVariableIntroducer;
import consulo.language.editor.refactoring.introduce.inplace.OccurrencesChooser;
import consulo.language.editor.refactoring.rename.inplace.SelectableInlayPresentation;
import consulo.language.editor.refactoring.rename.inplace.TemplateInlayUtil;
import consulo.language.editor.template.TemplateManager;
import consulo.language.editor.template.TemplateState;
import consulo.language.psi.PsiDocumentManager;
import consulo.language.psi.PsiElement;
import consulo.language.psi.util.PsiTreeUtil;
import consulo.localize.LocalizeValue;
import consulo.project.Project;
import consulo.ui.Component;
import consulo.ui.RadioGroup;
import consulo.ui.annotation.RequiredUIAccess;
import consulo.ui.layout.VerticalLayout;
import consulo.util.lang.StringUtil;
import org.jspecify.annotations.Nullable;

import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.function.Consumer;

/**
 * @author ven
 */
public class JSIntroduceVariableHandler extends JSBaseIntroduceHandler<JSStatement, Settings, JSIntroduceVariableDialog> {
    private static final TokenSet DECLARATION_KEYWORDS =
        TokenSet.create(JSTokenTypes.VAR_KEYWORD, JSTokenTypes.LET_KEYWORD, JSTokenTypes.CONST_KEYWORD);

    @Override
    protected String getRefactoringName() {
        return JavaScriptLocalize.javascriptIntroduceVariableTitle().get();
    }

    @Override
    protected LocalizeValue getCannotIntroduceMessage() {
        return JavaScriptLocalize.javascriptIntroduceVariableErrorNoExpressionSelected();
    }

    @Override
    protected String getDeclText(Settings settings) {
        return keyword(settings.getIntroducedVarType()) + " " + settings.getVariableName();
    }

    @Override
    @RequiredUIAccess
    protected JSIntroduceVariableDialog createDialog(Project project, JSExpression expression, JSExpression[] occurrences) {
        return new JSIntroduceVariableDialog(project, occurrences, expression);
    }

    /**
     * In place, as the other languages introduce a variable: the declaration goes in under a suggested name, the name is
     * typed right in the editor, and whether it is a var, a let or a const is behind the gear after it. The dialog is
     * left for an editor which renames in a dialog.
     */
    @Override
    @RequiredUIAccess
    protected void chooseSettings(
        Project project,
        Editor editor,
        JSExpression expression,
        JSExpression[] occurrences,
        Consumer<Settings> then
    ) {
        if (!editor.getSettings().isVariableInplaceRenameEnabled() || Application.get().isUnitTestMode()) {
            super.chooseSettings(project, editor, expression, occurrences, then);
            return;
        }

        String name = suggestName(expression);
        if (occurrences.length > 1) {
            OccurrencesChooser.<JSExpression>simpleChooser(editor).showChooser(
                expression,
                List.of(occurrences),
                choice -> then.accept(new InplaceSettings(name, choice == OccurrencesChooser.ReplaceChoice.ALL))
            );
        }
        else {
            then.accept(new InplaceSettings(name, false));
        }
    }

    @Override
    @RequiredUIAccess
    protected void afterIntroduce(Project project, Editor editor, Settings settings, IntroduceResult result) {
        if (!(settings instanceof InplaceSettings)) {
            return;
        }
        JSVariable[] variables = result.declaration().getVariables();
        PsiElement nameIdentifier = variables.length == 0 ? null : variables[0].getNameIdentifier();
        if (nameIdentifier == null) {
            return;
        }

        editor.getCaretModel().moveToOffset(nameIdentifier.getTextOffset());
        Set<String> names = new LinkedHashSet<>();
        names.add(settings.getVariableName());
        new JSInplaceVariableIntroducer(variables[0], editor, project, result.references())
            .performInplaceRefactoring(new LinkedHashSet<>(names));
    }

    /**
     * The name the variable starts with: the one the expression suggests when it is an identifier - a type of it may
     * not be - and a plain one otherwise.
     */
    @RequiredReadAction
    private static String suggestName(JSExpression expression) {
        String name = JSBaseIntroduceDialog.suggestName(expression);
        String decapitalized = name == null ? null : StringUtil.decapitalize(name);
        NamesValidator validator = NamesValidator.forLanguage(expression.getContainingFile().getLanguage());
        Project project = expression.getProject();
        if (StringUtil.isEmpty(decapitalized)
            || !validator.isIdentifier(decapitalized, project)
            || validator.isKeyword(decapitalized, project)) {
            return "value";
        }
        return decapitalized;
    }

    private static String keyword(Settings.IntroducedVarType type) {
        return type.name().toLowerCase(Locale.ROOT);
    }

    private record InplaceSettings(String name, boolean replaceAll) implements Settings {
        @Override
        public boolean isReplaceAllOccurences() {
            return replaceAll;
        }

        @Override
        public String getVariableName() {
            return name;
        }

        @Override
        public @Nullable String getVariableType() {
            return null;
        }

        @Override
        public IntroducedVarType getIntroducedVarType() {
            return JSIntroduceVariableDialog.ourLastIntroduceType;
        }
    }

    private static class JSInplaceVariableIntroducer extends InplaceVariableIntroducer<JSExpression> {
        @RequiredReadAction
        JSInplaceVariableIntroducer(JSVariable variable, Editor editor, Project project, List<JSExpression> references) {
            super(
                variable,
                editor,
                project,
                JavaScriptLocalize.javascriptIntroduceVariableTitle().get(),
                references.toArray(new JSExpression[0]),
                null
            );
            // the lookup of the name tells how to reach the options behind the gear
            initPopupOptionsAdvertisement();
        }

        /**
         * The options are behind a gear after the name: whether the variable is a var, a let or a const.
         */
        @Override
        @RequiredUIAccess
        protected void afterTemplateStart() {
            super.afterTemplateStart();
            TemplateState templateState = TemplateManager.getInstance(myProject).getTemplateState(myEditor);
            if (templateState == null) {
                return;
            }

            TextRange currentVariableRange = templateState.getCurrentVariableRange();
            if (currentVariableRange == null) {
                return;
            }

            SelectableInlayPresentation presentation = TemplateInlayUtil.createSettingsPresentation(templateState.getEditor());
            TemplateInlayUtil.SelectableTemplateElement templateElement = new TemplateInlayUtil.SelectableTemplateElement(presentation);
            TemplateInlayUtil.createNavigatableButtonWithPopup(
                templateState,
                currentVariableRange.getEndOffset(),
                presentation,
                createOptions(),
                templateElement,
                false
            );
        }

        @RequiredUIAccess
        private Component createOptions() {
            VerticalLayout options = VerticalLayout.create();
            RadioGroup<Settings.IntroducedVarType> kinds = RadioGroup.create();
            kinds.fillToLayout(options, List.of(Settings.IntroducedVarType.values()), type -> LocalizeValue.of(keyword(type)));
            Settings.IntroducedVarType current = currentKind();
            kinds.setValue(current != null ? current : JSIntroduceVariableDialog.ourLastIntroduceType, false);
            kinds.addValueListener(this::setKind);
            return options;
        }

        @RequiredReadAction
        private Settings.@Nullable IntroducedVarType currentKind() {
            ASTNode keyword = keywordNode(declaration());
            if (keyword == null) {
                return null;
            }
            for (Settings.IntroducedVarType type : Settings.IntroducedVarType.values()) {
                if (keyword(type).equals(keyword.getText())) {
                    return type;
                }
            }
            return null;
        }

        /**
         * The declaration is a var, a let or a const from now on, and so are the next ones.
         */
        @RequiredUIAccess
        private void setKind(Settings.IntroducedVarType type) {
            JSIntroduceVariableDialog.ourLastIntroduceType = type;
            WriteCommandAction.runWriteCommandAction(myProject, getCommandName(), getCommandName(), () -> {
                PsiDocumentManager.getInstance(myProject).commitDocument(myEditor.getDocument());
                ASTNode keyword = keywordNode(declaration());
                if (keyword == null || keyword(type).equals(keyword.getText())) {
                    return;
                }
                ASTNode statement = JSChangeUtil.createStatementFromText(myProject, keyword(type) + " a = 0;");
                ASTNode replacement = statement == null ? null : statement.findChildByType(DECLARATION_KEYWORDS);
                if (replacement != null) {
                    keyword.getTreeParent().replaceChild(keyword, replacement.copyElement());
                }
            });
        }

        @Nullable
        @RequiredReadAction
        private JSVarStatement declaration() {
            return PsiTreeUtil.getParentOfType(getVariable(), JSVarStatement.class);
        }

        @Nullable
        @RequiredReadAction
        private static ASTNode keywordNode(@Nullable JSVarStatement declaration) {
            return declaration == null ? null : declaration.getNode().findChildByType(DECLARATION_KEYWORDS);
        }
    }
}
