package consulo.typescript.it;

import consulo.it.CodeInsightTestFixture;
import consulo.it.HeadlessProjectExtension;
import consulo.javascript.language.JavaScriptFileType;
import consulo.typescript.TypeScriptFileType;
import consulo.virtualFileSystem.fileType.FileTypeRegistry;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * The extensions of an ECMAScript module (mjs, mts) and of a CommonJS module (cjs, cts) of Node.js.
 */
@ExtendWith(HeadlessProjectExtension.class)
public class ModuleFileTypeTest {
    @Test
    public void testJavaScriptModuleExtensions(CodeInsightTestFixture fixture) {
        FileTypeRegistry registry = FileTypeRegistry.getInstance();
        assertEquals(JavaScriptFileType.INSTANCE, registry.getFileTypeByFileName("rollup.config.mjs"));
        assertEquals(JavaScriptFileType.INSTANCE, registry.getFileTypeByFileName("index.cjs"));
        assertEquals(JavaScriptFileType.INSTANCE, registry.getFileTypeByFileName("index.js"));
    }

    @Test
    public void testTypeScriptModuleExtensions(CodeInsightTestFixture fixture) {
        FileTypeRegistry registry = FileTypeRegistry.getInstance();
        assertEquals(TypeScriptFileType.INSTANCE, registry.getFileTypeByFileName("index.d.mts"));
        assertEquals(TypeScriptFileType.INSTANCE, registry.getFileTypeByFileName("index.cts"));
        assertEquals(TypeScriptFileType.INSTANCE, registry.getFileTypeByFileName("index.ts"));
    }
}
