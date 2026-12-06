package consulo.typescript.it;

import consulo.application.ReadAction;
import consulo.it.CodeInsightTestFixture;
import consulo.it.HeadlessProjectExtension;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiFile;
import consulo.language.psi.PsiReference;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * A const is visible in the block (or for statement) that declares it, not in the whole function like a var (issue #45).
 */
@ExtendWith(HeadlessProjectExtension.class)
public class JavaScriptBlockScopeTest {
    @Test
    public void testConstNotVisibleAfterItsBlock(CodeInsightTestFixture fixture) throws Exception {
        assertUnresolved(fixture, "function f() {\n  { const inner = 1; }\n  return inn<caret>er;\n}\n");
    }

    @Test
    public void testConstOfSiblingBlocks(CodeInsightTestFixture fixture) throws Exception {
        String text = "function foo(bar) {\n"
            + "  if (bar) { const qux = 'a'; console.log(qux); }\n"
            + "  else { const qux = 'b'; console.log(q<caret>ux); }\n"
            + "}\n";
        PsiElement target = PredefinedLibraryResolveTest.resolve(fixture, "js", text);
        assertEquals(text.indexOf("qux = 'b'"), ReadAction.compute(target::getTextOffset));
    }

    @Test
    public void testTopLevelConstUsedBeforeItsDeclaration(CodeInsightTestFixture fixture) throws Exception {
        String text = "function g() { return LIM<caret>IT; }\nconst LIMIT = 1;\n";
        PsiElement target = PredefinedLibraryResolveTest.resolve(fixture, "js", text);
        assertEquals(text.replace("<caret>", "").indexOf("LIMIT = 1"), ReadAction.compute(target::getTextOffset));
    }

    @Test
    public void testForOfConst(CodeInsightTestFixture fixture) throws Exception {
        PredefinedLibraryResolveTest.resolve(fixture, "js", "function f(a) {\n  for (const x of a) { console.log(<caret>x); }\n}\n");
        assertUnresolved(fixture, "function f(a) {\n  for (const x of a) { }\n  return <caret>x;\n}\n");
    }

    @Test
    public void testVarStaysFunctionScoped(CodeInsightTestFixture fixture) throws Exception {
        PredefinedLibraryResolveTest.resolve(fixture, "js", "function f() {\n  { var inner = 1; }\n  return inn<caret>er;\n}\n");
    }

    /**
     * The parameters of a method of an object literal: a plain one, an async one with a computed name.
     */
    @Test
    public void testObjectLiteralMethodParameters(CodeInsightTestFixture fixture) throws Exception {
        String plain = "const o = {\n  provide(document, position) {\n    return posi<caret>tion;\n  }\n};\n";
        PsiElement target = PredefinedLibraryResolveTest.resolve(fixture, "js", plain);
        assertEquals(plain.indexOf("position)"), ReadAction.compute(target::getTextOffset));

        String computed = "const name = 'p';\nconst o = {\n  async [name](document, position) {\n    return posi<caret>tion;\n  }\n};\n";
        target = PredefinedLibraryResolveTest.resolve(fixture, "js", computed);
        assertEquals(computed.indexOf("position)"), ReadAction.compute(target::getTextOffset));
    }

    /**
     * A function named like a contextual keyword (get, set, of): its name is an identifier.
     */
    @Test
    public void testFunctionNamedGet(CodeInsightTestFixture fixture) throws Exception {
        String text = "function get(key) {\n  return key;\n}\nconst v = ge<caret>t('a');\n";
        PsiElement target = PredefinedLibraryResolveTest.resolve(fixture, "js", text);
        assertEquals(text.indexOf("get(key)"), ReadAction.compute(target::getTextOffset));
    }

    /**
     * The parameter of an arrow function without parentheses: data => data.length.
     */
    @Test
    public void testArrowParameterWithoutParentheses(CodeInsightTestFixture fixture) throws Exception {
        String text = "const lengths = ['a'].map(data => da<caret>ta.length);\n";
        PsiElement target = PredefinedLibraryResolveTest.resolve(fixture, "js", text);
        assertEquals(text.indexOf("data =>"), ReadAction.compute(target::getTextOffset));
    }

    /**
     * The parameter of an arrow function whose body is an assignment: data => errors += data.
     */
    @Test
    public void testArrowParameterInAssignmentBody(CodeInsightTestFixture fixture) throws Exception {
        String text = "let errors = '';\n['a'].forEach(data => errors += da<caret>ta.length);\n";
        PsiElement target = PredefinedLibraryResolveTest.resolve(fixture, "js", text);
        assertEquals(text.indexOf("data =>"), ReadAction.compute(target::getTextOffset));
    }

    /**
     * The destructured const of a for of statement is of the loop: before the loop, the name is the function of the file.
     */
    @Test
    public void testDestructuredForOfConstNotVisibleBeforeLoop(CodeInsightTestFixture fixture) throws Exception {
        String text = "function name(family) {\n  return family;\n}\n"
            + "function build(tables) {\n  const n = na<caret>me('a');\n  for (const [name, data] of tables) {\n    console.log(name, data);\n  }\n}\n";
        PsiElement target = PredefinedLibraryResolveTest.resolve(fixture, "js", text);
        assertEquals(text.indexOf("name(family)"), ReadAction.compute(target::getTextOffset));
    }

    /**
     * A property of the object literal a function of JavaScript returns: bitmaps.cbdt of return { cblc, cbdt }.
     */
    @Test
    public void testPropertyOfReturnedObjectLiteral(CodeInsightTestFixture fixture) throws Exception {
        String text = "function colorBitmaps(strikes) {\n  const cblc = 1;\n  const cbdt = 2;\n  return { cblc, cbdt };\n}\n"
            + "const bitmaps = colorBitmaps([]);\nconst data = bitmaps.cb<caret>dt;\n";
        PsiElement target = PredefinedLibraryResolveTest.resolve(fixture, "js", text);
        assertEquals(text.indexOf("cbdt }"), ReadAction.compute(target::getTextOffset));
    }

    /**
     * A member of a class of a file outside of the source folders (a module with a content root only): the resolve scope
     * hasn't the file, the class is the one new refers to.
     */
    @Test
    public void testClassOutsideOfSourceFolder(CodeInsightTestFixture fixture) throws Exception {
        String text = "class OutsideView {\n  load(refresh) {\n    return refresh;\n  }\n}\n"
            + "function register() {\n  const view = new OutsideView();\n  return params => view.load(params);\n}\n";
        PsiFile file = fixture.addFileToProject("outside.js", text);
        ReadAction.run(() -> {
            PsiReference reference = file.findReferenceAt(text.indexOf("load(params)"));
            assertNotNull(reference);
            PsiElement target = reference.resolve();
            assertNotNull(target);
            assertEquals(text.indexOf("load(refresh)"), target.getTextOffset());
        });
    }

    private static void assertUnresolved(CodeInsightTestFixture fixture, String text) throws Exception {
        fixture.configureByText("app" + Integer.toHexString(text.hashCode()) + ".js", text);
        PsiReference reference = fixture.getReferenceAtCaretPositionWithAssertion();
        assertNull(ReadAction.compute(reference::resolve), text);
    }
}
