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

package org.apache.couchdb.nouveau.core;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertThrows;

import com.fasterxml.jackson.databind.ObjectMapper;
import jakarta.ws.rs.WebApplicationException;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.concurrent.Executors;
import java.util.concurrent.ForkJoinPool;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import org.apache.couchdb.nouveau.api.IndexDefinition;
import org.apache.couchdb.nouveau.api.SearchRequest;
import org.apache.couchdb.nouveau.lucene.ParallelSearcherFactory;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

public class IndexManagerTest {

    private Path rootDir;
    private IndexManager manager;
    private ScheduledExecutorService executorService;

    @BeforeEach
    public void setupManager(@TempDir Path path) throws Exception {
        executorService = Executors.newScheduledThreadPool(2);
        rootDir = path;

        var mapper = new ObjectMapper();
        mapper.findAndRegisterModules();

        manager = new IndexManager();
        manager.setRootDir(path);
        manager.setObjectMapper(mapper);
        manager.setCommitIntervalSeconds(10);
        manager.setScheduledExecutorService(executorService);
        manager.setSearcherFactory(new ParallelSearcherFactory(ForkJoinPool.commonPool()));
        manager.start();
    }

    @AfterEach
    public void cleanup() throws Exception {
        executorService.shutdownNow();
        executorService.awaitTermination(5, TimeUnit.SECONDS);
        manager.stop();
    }

    @Test
    public void managerReturnsUsableIndex() throws Exception {
        final IndexDefinition indexDefinition = new IndexDefinition();
        manager.create("foo", indexDefinition);
        var searchRequest = new SearchRequest.Builder().setQuery("*:*").build();
        var searchResults = manager.with("foo", (index) -> index.search(searchRequest));
        assertThat(searchResults.totalHits()).isEqualTo(0);
    }

    @Test
    public void managerReopensAClosedIndex() throws Exception {
        final IndexDefinition indexDefinition = new IndexDefinition();

        manager.create("bar", indexDefinition);

        manager.with("bar", (index) -> {
            index.close();
            return null;
        });

        final boolean isOpen = manager.with("bar", (index) -> {
            return index.isOpen();
        });
        assertThat(isOpen);
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    public void deleteAllRemovesIndexByName(final boolean shouldOpen) throws Exception {
        assertThat(countIndexes()).isEqualTo(0);
        var index = create("bar", shouldOpen);
        assertThat(countIndexes()).isEqualTo(1);
        manager.deleteAll("bar", null);
        assertClosed(index);
        assertThat(countIndexes()).isEqualTo(0);
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    public void deleteAllRemovesIndexByPath(final boolean shouldOpen) throws Exception {
        assertThat(countIndexes()).isEqualTo(0);
        var index = create("foo/bar", shouldOpen);
        assertThat(countIndexes()).isEqualTo(1);
        manager.deleteAll("foo/bar", null);
        assertClosed(index);
        assertThat(countIndexes()).isEqualTo(0);
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    public void deleteAllRemovesIndexByGlob(final boolean shouldOpen) throws Exception {
        assertThat(countIndexes()).isEqualTo(0);
        var index = create("foo/bar", shouldOpen);
        assertThat(countIndexes()).isEqualTo(1);
        manager.deleteAll("foo/*", null);
        assertClosed(index);
        assertThat(countIndexes()).isEqualTo(0);
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    public void deleteAllRemovesIndexByGlobExceptExclusions(final boolean shouldOpen) throws Exception {
        assertThat(countIndexes()).isEqualTo(0);
        create("foo/bar", shouldOpen);
        var index = create("foo/baz", shouldOpen);
        assertThat(countIndexes()).isEqualTo(2);
        manager.deleteAll("foo/*", List.of("bar"));
        assertClosed(index);
        assertThat(countIndexes()).isEqualTo(1);
    }

    @Test
    public void blockRootDirEscape() throws Exception {
        final IndexDefinition indexDefinition = new IndexDefinition();
        assertThrows(WebApplicationException.class, () -> manager.create("../foo", indexDefinition));
    }

    private Index create(final String name, final boolean shouldOpen) throws Exception {
        manager.create(name, new IndexDefinition());
        if (shouldOpen) {
            final Index index = manager.with(name, (i) -> i);
            assertThat(index.isOpen()).isTrue();
            return index;
        }
        return null;
    }

    private void assertClosed(final Index index) {
        if (index != null) {
            assertThat(index.isOpen()).isFalse();
        }
    }

    private long countIndexes() throws IOException {
        try (var stream =
                Files.find(rootDir, 10, (p, attr) -> p.getFileName().toString().equals("index_definition.json"))) {
            return stream.count();
        }
    }
}
