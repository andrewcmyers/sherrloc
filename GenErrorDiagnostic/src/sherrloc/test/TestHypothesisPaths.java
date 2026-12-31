package sherrloc.test;

import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;

import java.io.File;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

import org.junit.Test;

import sherrloc.diagnostic.ConstraintCheck;
import sherrloc.diagnostic.DiagnosticOptions;
import sherrloc.diagnostic.DiagnosticOptions.Mode;
import sherrloc.diagnostic.ErrorDiagnosis;

/**
 * Tests of whether constraints are reported as errors. Each file in a test directory is checked
 * by both the full analysis and the reducing check. A file whose name ends in {@code _W.con} must
 * be reported as an error, and any other file must not. Each check runs several times, since a
 * result that depends on hash iteration order is a bug.
 */
public class TestHypothesisPaths {

    private static final int RUNS = 5;

    /**
     * A flow holds only if it is satisfiable along every path between its ends, each under the
     * hypotheses on that path's edges, so paths with different hypotheses must never be merged.
     */
    @Test
    public void hypothesisPaths() throws Exception {
        checkFiles("tests/hypothesis-paths");
    }

    /**
     * Lower bounds of the components of a meet bound the meet, and upper bounds of the components
     * of a join bound the join, even if the bounds are related only by assumptions or not at all.
     */
    @Test
    public void meetsAndJoins() throws Exception {
        checkFiles("tests/meets-joins");
    }

    private static void checkFiles(String dir) throws Exception {
        File[] files = new File(dir).listFiles((d, name) -> name.endsWith(".con"));
        assertTrue("no test files in " + dir, files != null && files.length > 0);
        Arrays.sort(files);
        List<String> failures = new ArrayList<>();
        for (File f : files) {
            boolean expectError = f.getName().endsWith("_W.con");
            for (int run = 0; run < RUNS; run++) {
                boolean fullError = ErrorDiagnosis.getAnalysisInstance(f.getPath(), Mode.CONS)
                        .getUnsatPathNumber() > 0;
                if (fullError != expectError) {
                    failures.add(f.getName() + ": full analysis "
                            + (fullError ? "reports an error" : "reports no error")
                            + " (run " + (run + 1) + ")");
                    break;
                }
                boolean checkError = !ConstraintCheck
                        .getAnalysisInstance(new DiagnosticOptions(f.getPath(), Mode.CONS))
                        .getConstraintResult().success();
                if (checkError != expectError) {
                    failures.add(f.getName() + ": reducing check "
                            + (checkError ? "reports an error" : "reports no error")
                            + " (run " + (run + 1) + ")");
                    break;
                }
            }
        }
        if (!failures.isEmpty()) {
            fail(failures.size() + " case(s) failed:\n" + String.join("\n", failures));
        }
    }
}
