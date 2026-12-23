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

package com.intellij.lang.javascript.impl.refactoring;

import com.intellij.lang.javascript.psi.*;
import com.intellij.lang.javascript.psi.impl.JSEmbeddedContentImpl;
import com.intellij.lang.javascript.psi.resolve.JSResolveUtil;
import com.intellij.lang.javascript.psi.resolve.ResolveProcessor;
import consulo.annotation.access.RequiredReadAction;
import consulo.application.Application;
import consulo.javascript.localize.JavaScriptLocalize;
import consulo.language.Language;
import consulo.language.editor.refactoring.NamesValidator;
import consulo.language.editor.refactoring.ui.ConflictsDialogDescriptor;
import consulo.language.editor.refactoring.util.CommonRefactoringUtil;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiFile;
import consulo.language.psi.ResolveResult;
import consulo.language.psi.util.PsiTreeUtil;
import consulo.localize.LocalizeValue;
import consulo.project.Project;
import consulo.ui.annotation.RequiredUIAccess;
import consulo.ui.ex.awt.DialogWrapper;
import consulo.ui.ex.awt.Messages;
import consulo.ui.ex.awt.util.Alarm;
import consulo.util.lang.ref.SimpleReference;

import org.jspecify.annotations.Nullable;

import javax.swing.*;
import java.awt.event.KeyAdapter;
import java.awt.event.KeyEvent;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CompletableFuture;

/**
 * @author ven
 */
public abstract class JSBaseIntroduceDialog extends DialogWrapper implements BaseIntroduceSettings {
    private final Project myProject;
    private final JSExpression[] myOccurrences;
    protected final JSExpression myMainOccurrence;

    private Alarm myAlarm = new Alarm(Alarm.ThreadToUse.SWING_THREAD);

    @RequiredUIAccess
    protected JSBaseIntroduceDialog(
        Project project,
        JSExpression[] occurrences,
        JSExpression mainOccurrence,
        LocalizeValue title
    ) {
        super(project, false);

        myProject = project;
        myOccurrences = occurrences;
        myMainOccurrence = mainOccurrence;
        setTitle(title);
    }

    @RequiredReadAction
    protected void doInit() {
        JCheckBox replaceAllCheckBox = getReplaceAllCheckBox();
        if (myOccurrences.length > 1) {
            replaceAllCheckBox.setText(JavaScriptLocalize.javascriptIntroduceVariableReplaceAllOccurrences(myOccurrences.length).get());
        }
        else {
            replaceAllCheckBox.setVisible(false);
        }

        JTextField nameField = getNameField();
        nameField.setText(suggestCandidateName(myMainOccurrence));
        nameField.selectAll();

        nameField.addKeyListener(new KeyAdapter() {
            @Override
            public void keyPressed(KeyEvent e) {
                initiateValidation();
            }
        });

        replaceAllCheckBox.setFocusable(false);

        JComboBox typeField = getVarTypeField();

        List<String> possibleTypes = new ArrayList<>();
        String type = JSResolveUtil.getExpressionType(myMainOccurrence, myMainOccurrence.getContainingFile());
        possibleTypes.add(type);

        typeField.setModel(new DefaultComboBoxModel(possibleTypes.toArray(new Object[possibleTypes.size()])));

        init();

        SwingUtilities.invokeLater(this::initiateValidation);
    }

    @RequiredReadAction
    protected String suggestCandidateName(JSExpression mainOccurrence) {
        return suggestName(mainOccurrence);
    }

    /**
     * The name an expression suggests for a variable holding it: what it calls or refers to, or the type it has.
     */
    @Nullable
    @RequiredReadAction
    public static String suggestName(JSExpression expression) {
        String s = evaluateCandidate(expression);
        return s != null ? s.replace('.', '_') : null;
    }

    @RequiredReadAction
    private static String evaluateCandidate(JSExpression mainOccurrence) {
        if (mainOccurrence instanceof JSCallExpression call) {
            mainOccurrence = call.getMethodExpression();
        }

        if (mainOccurrence instanceof JSReferenceExpression refExpr) {
            ResolveResult[] results = refExpr.multiResolve(false);

            if (results.length > 0) {
                PsiElement element = results[0].getElement();

                if (element instanceof JSFunction function) {
                    String typeString = function.getReturnTypeString();
                    if (isValidIdentifier(typeString, refExpr)) {
                        return typeString;
                    }
                    return function.getName();
                }
                else if (element instanceof JSVariable variable) {
                    String typeString = variable.getTypeString();
                    if (isValidIdentifier(typeString, refExpr)) {
                        return typeString;
                    }
                    return typeString;
                }
            }

            return refExpr.getReferencedName();
        }
        else if (mainOccurrence.getParent() instanceof JSArgumentList argList) {
            JSParameter param = JSResolveUtil.findParameterForUsedArgument(mainOccurrence, argList);
            if (param != null) {
                return param.getName();
            }
        }

        return JSResolveUtil.getExpressionType(mainOccurrence, mainOccurrence.getContainingFile());
    }

    @RequiredReadAction
    private static boolean isValidIdentifier(String typeString, PsiElement context) {
        if (typeString == null) {
            return false;
        }
        Language language = context.getContainingFile().getLanguage();
        return NamesValidator.forLanguage(language).isIdentifier(typeString, context.getProject());
    }

    protected abstract JTextField getNameField();

    protected abstract JPanel getPanel();

    protected abstract JCheckBox getReplaceAllCheckBox();

    private void initiateValidation() {
        myAlarm.cancelAllRequests();
        myAlarm.addRequest(
            () -> {
                String nameCandidate = getNameField().getText();
                setOKActionEnabled(nameCandidate.length() != 0 && isValidName(nameCandidate));
            },
            100,
            Application.get().getCurrentModalityState()
        );
    }

    @Override
    @RequiredUIAccess
    public JComponent getPreferredFocusedComponent() {
        return getNameField();
    }

    @Override
    protected JComponent createCenterPanel() {
        return getPanel();
    }

    @Override
    @RequiredUIAccess
    protected void doOKAction() {
        String name = getVariableName();
        if (name.length() == 0 || !isValidName(name)) {
            Messages.showErrorDialog(
                myProject,
                JavaScriptLocalize.javascriptIntroduceVariableInvalidName().get(),
                JavaScriptLocalize.javascriptIntroduceVariableTitle().get()
            );
            getNameField().requestFocus();
            return;
        }

        checkConflicts(name).whenComplete((ok, error) -> {
            if (Boolean.TRUE.equals(ok)) {
                super.doOKAction();
            }
        });
    }

    @RequiredUIAccess
    private CompletableFuture<Boolean> checkConflicts(String name) {
        PsiElement tmp = isReplaceAllOccurences() ? PsiTreeUtil.findCommonParent(myOccurrences) : myMainOccurrence;
        assert tmp != null;
        JSElement scope = PsiTreeUtil.getNonStrictParentOfType(tmp, JSBlockStatement.class, JSFile.class, JSEmbeddedContentImpl.class);
        assert scope != null;

        final SimpleReference<JSNamedElement> existing = new SimpleReference<>();
        scope.accept(new JSElementVisitor() {
            @Override
            public void visitJSElement(JSElement node) {
                if (existing.isNull()) {
                    node.acceptChildren(this);
                }
            }

            @Override
            @RequiredReadAction
            public void visitJSVariable(JSVariable node) {
                if (name.equals(node.getName())) {
                    existing.set(node);
                }
                super.visitJSVariable(node);
            }

            @Override
            @RequiredReadAction
            public void visitJSFunctionDeclaration(JSFunction node) {
                if (name.equals(node.getName())) {
                    existing.set(node);
                }
                super.visitJSFunctionDeclaration(node);
            }
        });

        if (existing.isNull()) {
            ResolveProcessor processor = new ResolveProcessor(name);
            JSResolveUtil.treeWalkUp(processor, scope, null, scope);
            PsiElement resolved = processor.getResult();
            if (resolved instanceof JSNamedElement namedElement) {
                existing.set(namedElement);
            }
        }

        if (existing.isNull()) {
            return CompletableFuture.completedFuture(Boolean.TRUE);
        }
        return showConflictsDialog(existing.get(), name);
    }

    @RequiredUIAccess
    private CompletableFuture<Boolean> showConflictsDialog(JSNamedElement existing, String name) {
        LocalizeValue message = existing instanceof JSFunction
            ? JavaScriptLocalize.javascriptIntroduceVariableFunctionAlreadyExists(CommonRefactoringUtil.htmlEmphasize(name))
            : JavaScriptLocalize.javascriptIntroduceVariableVariableAlreadyExists(CommonRefactoringUtil.htmlEmphasize(name));
        return new ConflictsDialogDescriptor(myProject, message).showAsync();
    }

    @Override
    public boolean isReplaceAllOccurences() {
        return getReplaceAllCheckBox().isSelected();
    }

    @Override
    public String getVariableName() {
        return getNameField().getText().trim();
    }

    @Override
    public String getVariableType() {
        return (String)getVarTypeField().getSelectedItem();
    }

    private boolean isValidName(String name) {
        PsiFile containingFile = myMainOccurrence.getContainingFile();
        return NamesValidator.forLanguage(containingFile.getLanguage()).isIdentifier(name, myProject);
    }

    public abstract JComboBox getVarTypeField();
}