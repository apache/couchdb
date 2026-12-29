//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
//     http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

package org.apache.couchdb.nouveau;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.condition.OS.LINUX;
import static org.junit.jupiter.api.condition.OS.MAC;

import java.nio.file.Files;
import java.nio.file.Path;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.io.TempDir;

public class NouveauApplicationConfigurationTest {

    @Test
    @EnabledOnOs({LINUX, MAC})
    public void resolveRootDirSymlink(@TempDir final Path tempDir) throws Exception {
        var realPath = Files.createDirectory(tempDir.resolve("real"));
        var symbolicPath = Files.createSymbolicLink(tempDir.resolve("symlink"), tempDir.resolve("real"));

        var config = new NouveauApplicationConfiguration();
        config.setRootDir(symbolicPath);

        assertThat(Files.isSymbolicLink(config.getRootDir())).isFalse();
        assertThat(Files.isSameFile(realPath, config.getRootDir())).isTrue();
    }
}
