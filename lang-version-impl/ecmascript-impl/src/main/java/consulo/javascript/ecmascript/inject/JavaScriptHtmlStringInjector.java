package consulo.javascript.ecmascript.inject;

import com.intellij.lang.javascript.psi.JSArgumentList;
import com.intellij.lang.javascript.psi.JSAssignmentExpression;
import com.intellij.lang.javascript.psi.JSCallExpression;
import com.intellij.lang.javascript.psi.JSDefinitionExpression;
import com.intellij.lang.javascript.psi.JSExpression;
import com.intellij.lang.javascript.psi.JSLiteralExpression;
import com.intellij.lang.javascript.psi.JSReferenceExpression;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.document.util.TextRange;
import consulo.html.language.HTMLLanguage;
import consulo.javascript.ecmascript.psi.ES6StringTemplateExpression;
import consulo.language.inject.MultiHostInjector;
import consulo.language.inject.MultiHostRegistrar;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiLanguageInjectionHost;
import org.jspecify.annotations.Nullable;

import java.util.Set;

/**
 * HTML in the strings the DOM parses as markup: {@code el.innerHTML = '<b>a</b>'}, {@code outerHTML},
 * {@code el.insertAdjacentHTML('beforeend', '...')}, {@code document.write('...')},
 * {@code new DOMParser().parseFromString('...', 'text/html')}. By the names and the syntax only - injection runs on
 * every change, it doesn't resolve.
 *
 * @since 2026-10-31
 */
@ExtensionImpl
public class JavaScriptHtmlStringInjector implements MultiHostInjector {
    private static final Set<String> HTML_PROPERTIES = Set.of("innerHTML", "outerHTML");
    private static final Set<String> DOCUMENT_WRITE = Set.of("write", "writeln");

    @Override
    public Class<? extends PsiElement> getElementClass() {
        return JSExpression.class;
    }

    @Override
    @RequiredReadAction
    public void injectLanguages(MultiHostRegistrar registrar, PsiElement context) {
        if (!(context instanceof PsiLanguageInjectionHost host) || !host.isValidHost() || !isHtmlString((JSExpression) context)) {
            return;
        }
        if (context instanceof ES6StringTemplateExpression template) {
            // the text between the substitutions: `<li>${name}</li>`
            TextRange[] ranges = template.getStringRanges();
            if (ranges.length == 0) {
                return;
            }
            registrar.startInjecting(HTMLLanguage.INSTANCE);
            for (TextRange range : ranges) {
                registrar.addPlace(null, null, host, range);
            }
            registrar.doneInjecting();
        }
        else if (context instanceof JSLiteralExpression && context.getTextLength() >= 2) {
            String text = context.getText();
            char quote = text.charAt(0);
            if ((quote == '\'' || quote == '"') && text.charAt(text.length() - 1) == quote) {
                registrar.startInjecting(HTMLLanguage.INSTANCE)
                    .addPlace(null, null, host, new TextRange(1, text.length() - 1))
                    .doneInjecting();
            }
        }
    }

    /**
     * Whether a string is markup by where it's written.
     */
    @RequiredReadAction
    private static boolean isHtmlString(JSExpression string) {
        PsiElement parent = string.getParent();
        if (parent instanceof JSAssignmentExpression assignment && assignment.getROperand() == string) {
            JSExpression target = assignment.getLOperand();
            if (target instanceof JSDefinitionExpression definition) {
                target = definition.getExpression();
            }
            return target instanceof JSReferenceExpression reference && HTML_PROPERTIES.contains(reference.getReferencedName());
        }
        if (!(parent instanceof JSArgumentList argumentList) || !(argumentList.getParent() instanceof JSCallExpression call)) {
            return false;
        }
        JSExpression[] arguments = argumentList.getArguments();
        int index = indexOf(arguments, string);
        String method = call.getMethodExpression() instanceof JSReferenceExpression reference ? reference.getReferencedName() : null;
        if (method == null || index < 0) {
            return false;
        }
        return switch (method) {
            case "insertAdjacentHTML" -> index == 1;
            case "setHTMLUnsafe" -> index == 0;
            case "parseFromString" -> index == 0 && arguments.length > 1 && isText(arguments[1], "text/html");
            default -> DOCUMENT_WRITE.contains(method) && isDocument(call);
        };
    }

    private static int indexOf(JSExpression[] arguments, JSExpression argument) {
        for (int i = 0; i < arguments.length; i++) {
            if (arguments[i] == argument) {
                return i;
            }
        }
        return -1;
    }

    @RequiredReadAction
    private static boolean isDocument(JSCallExpression call) {
        JSExpression method = call.getMethodExpression();
        JSExpression qualifier = method instanceof JSReferenceExpression reference ? reference.getQualifier() : null;
        return qualifier instanceof JSReferenceExpression document && "document".equals(document.getReferencedName());
    }

    @RequiredReadAction
    private static boolean isText(@Nullable JSExpression expression, String value) {
        if (!(expression instanceof JSLiteralExpression)) {
            return false;
        }
        String text = expression.getText();
        return text.length() == value.length() + 2 && text.substring(1, text.length() - 1).equals(value);
    }
}
