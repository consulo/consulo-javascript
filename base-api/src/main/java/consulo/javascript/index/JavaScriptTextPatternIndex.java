/*
 * Copyright 2013-2026 consulo.io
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

package consulo.javascript.index;

import consulo.annotation.access.RequiredReadAction;
import consulo.index.io.DataIndexer;
import consulo.index.io.EnumeratorStringDescriptor;
import consulo.index.io.ID;
import consulo.index.io.KeyDescriptor;
import consulo.language.psi.scope.GlobalSearchScope;
import consulo.language.psi.stub.FileBasedIndex;
import consulo.language.psi.stub.FileContent;
import consulo.language.psi.stub.ScalarIndexExtension;
import consulo.virtualFileSystem.VirtualFile;

import java.util.Collection;
import java.util.HashMap;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * The files of a language by the names a pattern finds in their text: {@code declare module "fs"} of declaration files,
 * the decorators of Angular entities. The files are scanned as text, not parsed - a lookup parses only the files having
 * the name.
 *
 * @since 2026-12-01
 */
public abstract class JavaScriptTextPatternIndex extends ScalarIndexExtension<String> {
    private final ID<String, Void> myId;
    private final Pattern myPattern;
    private final int myGroup;

    /**
     * @param group the group of the pattern with the name
     */
    protected JavaScriptTextPatternIndex(ID<String, Void> id, Pattern pattern, int group) {
        myId = id;
        myPattern = pattern;
        myGroup = group;
    }

    @Override
    public ID<String, Void> getName() {
        return myId;
    }

    @Override
    public DataIndexer<String, Void, FileContent> getIndexer() {
        return inputData -> {
            Map<String, Void> result = new HashMap<>();
            Matcher matcher = myPattern.matcher(inputData.getContentAsText());
            while (matcher.find()) {
                String name = matcher.group(myGroup);
                if (name != null && !name.isEmpty()) {
                    result.put(name, null);
                }
            }
            return result;
        };
    }

    @Override
    public KeyDescriptor<String> getKeyDescriptor() {
        return EnumeratorStringDescriptor.INSTANCE;
    }

    @Override
    public boolean dependsOnFileContent() {
        return true;
    }

    /**
     * The files of the scope having the name. Not in dumb mode.
     */
    @RequiredReadAction
    public static Collection<VirtualFile> getFiles(ID<String, Void> id, String name, GlobalSearchScope scope) {
        return FileBasedIndex.getInstance().getContainingFiles(id, name, scope);
    }
}
