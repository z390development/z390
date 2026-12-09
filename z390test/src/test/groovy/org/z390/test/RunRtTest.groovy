package org.z390.test

import org.junit.jupiter.api.Test
import org.junit.jupiter.api.DynamicTest
import org.junit.jupiter.api.TestFactory
import org.junit.jupiter.api.Test
import static org.junit.jupiter.api.DynamicTest.dynamicTest

class RunRtTest extends z390Test {
    var sysmac = basePath("mac")
    var syscpy = basePath("mac")
    var libs = ["SYSMAC(+${sysmac})", "SYSCPY(+${syscpy})"]
    var options  = ['noloadhigh bal notiming stats', *libs]

    // Factory for programs that need to be run - no output file comparisons needed
    @TestFactory
    Collection<DynamicTest> test_pgms() {
        var tests = []
        var modules = [
                'TESTACT1', 'TESTAIN1', 'TESTAIN2', 'TESTAIN3', 'TESTASM1', 'TESTASM2', 'TESTCAL1', 'TESTCAL2',
                'TESTCFD1', 'TESTCPY1', 'TESTCPY2', 'TESTCVB1', 'TESTCVBG', 'TESTDST1', 'TESTENT1'
        ]
        modules.each {
            module -> tests.add(
                    dynamicTest("test RT program ${module}", () -> test_module(module)))
        }
        return tests
    }

    // Test function for test factory test_pgms
    void test_module(String moduleName) {
        int rc = this.asmlg(basePath("rt", "test", moduleName), *options)
        this.printOutput()
        assert rc == 0
    }

    /**
     * DCB tests. setEnv false means the program uses DSNAME= and must not
     * inherit SYSUT1/SYSUT2/SYSOUT. outText/rptText true compares lines so CR/LF
     * differences are ignored; false compares raw bytes.
     */
    @TestFactory
    Collection<DynamicTest> test_dcb_pgms() {
        var cases = [
            [name: 'TESTDCB2', setEnv: true,  outRef: 'TF2', outText: false, rptText: true ],
            [name: 'TESTDCB3', setEnv: true,  outRef: 'TF1', outText: false, rptText: true ],
            [name: 'TESTDCB4', setEnv: true,  outRef: 'TF1', outText: true,  rptText: true ],
            [name: 'TESTDCB5', setEnv: true,  outRef: 'TF2', outText: false, rptText: true ],
            [name: 'TESTDCB6', setEnv: true,  outRef: 'TF2', outText: false, rptText: true ],
            [name: 'TESTDCB7', setEnv: true,  outRef: 'TF2', outText: true,  rptText: true ],
            [name: 'TESTDCB8', setEnv: true,  outRef: 'TF1', outText: false, rptText: true ],
            [name: 'TESTDCB9', setEnv: true,  outRef: 'TF2', outText: false, rptText: true ],
            [name: 'TESTDCBA', setEnv: false, outRef: 'TF1', outText: true,  rptText: true ],
            [name: 'TESTDCBB', setEnv: true,  outRef: 'TF1', outText: false, rptText: true ],
            [name: 'TESTDCBC', setEnv: false, outRef: 'TF1', outText: true,  rptText: true ],
            [name: 'TESTDCBD', setEnv: false, outRef: 'TF2', outText: true,  rptText: true ],
            [name: 'TESTDCBE', setEnv: false, outRef: 'TF2', outText: false, rptText: false],
            [name: 'TESTDCBF', setEnv: true,  outRef: 'TF2', outText: false, rptText: true ],
        ]
        return cases.collect { spec ->
            dynamicTest("test RT program ${spec.name}", () -> test_dcb(spec))
        }
    }

    // Test function for test factory test_dcb_pgms
    void test_dcb(Map spec) {
        // tests share this instance, so drop DD names left by the previous row.
        this.env = [:]
        def name = spec.name
        if (spec.setEnv) {
            env.put('SYSUT1', inputFile("${name}.TF1"))
            env.put('SYSUT2', basePath('rt', 'test', "${name}.OUT"))
            env.put('SYSOUT', basePath('rt', 'test', "${name}.RPT"))
        }
        int rc = this.asmlg(basePath('rt', 'test', name), *options)
        this.printOutput()
        assert rc == 0
        assertSameContent(basePath('rt', 'test', "${name}.OUT"),
                           inputFile("${name}.${spec.outRef}"),
                           spec.outText as boolean,
                           "${name}.OUT")
        assertSameContent(basePath('rt', 'test', "${name}.RPT"),
                           inputFile("${name}.TF3"),
                           spec.rptText as boolean,
                           "${name}.RPT")
    }

    // helper function: return plain name, or the same name with Ebcdic inserted before the last qualifier.
    private String inputFile(String fileName) {
        var path = basePath('rt', 'test', fileName)
        if (new File(path).isFile()) {
            return path
        }
        int dot = fileName.lastIndexOf('.')
        var ebcdicName = fileName.substring(0, dot) + '.EBCDIC' + fileName.substring(dot)
        return basePath('rt', 'test', ebcdicName)
    }

    // helper function for file comparisons - used by test_dcb
    private void assertSameContent(String actualPath, String expectedPath, boolean text, String label) {
        def actual = new File(actualPath)
        def expected = new File(expectedPath)
        assert actual.isFile(), "missing output ${actualPath}"
        assert expected.isFile(), "missing reference ${expectedPath}"
        if (text) {
            assert actual.readLines() == expected.readLines(), "${label} differs from ${expected.name}"
        } else {
            assert actual.bytes == expected.bytes, "${label} differs from ${expected.name}"
        }
    }

    //
    // Individual test cases, not covered by either factory above
    //

    @Test
    void test_TESTBLD1() {
        // Prerequisites for BLDL/LOAD: TESTSUB1 and DEMO load modules
        int rc = this.asml(basePath("rt", "test", "TESTSUB1"), *rt1Options)
        this.printOutput()
        assert rc == 0
        // the next step duplicates the DEMO assembly - that's easier than synchronizing with RunMvsTests
        rc = this.asml(basePath("mvs", "demo", "DEMO"), *rt1Options)
        this.printOutput()
        assert rc == 0
        
        var sys390 = "SYS390(${basePath('rt', 'test')}+${basePath('mvs', 'demo')})"
        rc = this.asmlg(basePath("rt", "test", "TESTBLD1"), *options, sys390)
        this.printOutput()
        assert rc == 0
    }

    @Test
    void test_TESTCDE1() {
        int rc = this.asmlg(basePath("rt", "test", "TESTCDE1"), *options)
        this.printOutput()
        assert rc == 0
        loadFile(basePath('rt', 'test', "TESTCDE1.TF1"), 'TF1')  // load reference file
        def expected = extractSnapLines(fileData.get('TF1'))     // extract SNAP lines
        def actual   = extractSnapLines(fileData.get('LOG'))     // actual SNAP lines
        assert expected == actual
    }

    @Test
    void test_TESTAWU1() {
        // RPI 971: AW/AU add unnormalized must shift the smaller operand fully
        // out once the characteristic difference reaches the mantissa width.
        int rc = this.asmlg(basePath("rt", "test", "TESTAWU1"), *options)
        this.printOutput()
        assert rc == 0
        loadFile(basePath('rt', 'test', "TESTAWU1.TF1"), 'TF1')
        def expected = fileData.get('TF1').readLines()
        def actual   = extractProgramLogLines(fileData.get('LOG'))
        assert expected == actual, "TESTAWU1.LOG WTO lines differ from TESTAWU1.TF1"
    }

    @Test
    void test_TESTCTD1() {
        int rc = this.asmlg(basePath("rt", "test", "TESTCTD1"), *options)
        this.printOutput()
        assert rc == 0
        loadFile(basePath('rt', 'test', "TESTCTD1.TF1"), 'TF1')
        def expected = fileData.get('TF1').readLines()
        def actual   = extractProgramLogLines(fileData.get('LOG'))
        assert expected == actual, "TESTCTD1.LOG WTO lines differ from TESTCTD1.TF1"
    }

    @Test
    void test_TESTDMP1() {
        int rc = this.asmlg(basePath("rt", "test", "TESTDMP1"), *options)
        this.printOutput()
        assert rc == 16
        loadFile(basePath('rt', 'test', "TESTDMP1.TF1"), 'TF1')
        def expected = fileData.get('TF1').readLines()
        def actual   = extractProgramLogLines(fileData.get('LOG'))
        assert expected == actual, "TESTDMP1.LOG dump lines differ from TESTDMP1.TF1"
    }

    @Test
    void test_TESTDMP2() {
        int rc = this.asmlg(basePath("rt", "test", "TESTDMP2"), *options, "dump")
        this.printOutput()
        assert rc == 16
        loadFile(basePath('rt', 'test', "TESTDMP2.TF1"), 'TF1')
        def expected = fileData.get('TF1').readLines()
        def actual   = extractProgramLogLines(fileData.get('LOG'))
        assert expected == actual, "TESTDMP2.LOG dump lines differ from TESTDMP2.TF1"
    }

    @Test
    void test_TESTDMP3() {
        int rc = this.asmlg(basePath("rt", "test", "TESTDMP3"), *options)
        this.printOutput()
        assert rc == 16
        loadFile(basePath('rt', 'test', "TESTDMP3.TF1"), 'TF1')
        def expected = fileData.get('TF1').readLines()
        def actual   = extractProgramLogLines(fileData.get('LOG'))
        assert expected == actual, "TESTDMP3.LOG dump lines differ from TESTDMP3.TF1"
    }

    @Test
    void test_TESTDMP4() {
        int rc = this.asmlg(basePath("rt", "test", "TESTDMP4"), *options)
        this.printOutput()
        assert rc == 0
        loadFile(basePath('rt', 'test', "TESTDMP4.TF2"), 'TF2')
        def expected = fileData.get('TF2').readLines()
         def path = basePath('rt', 'test') + File.separator
         def actual = extractProgramLogLines(fileData.get('LOG'))
             .collect { it.replace(path, '<path>') }
        assert expected == actual, "TESTDMP4.LOG SNAP dump lines differ from TESTDMP4.TF2"
    }

    @Test
    void test_TESTDMP5() {
        int rc = this.asmlg(basePath("rt", "test", "TESTDMP5"), *options, "dump", "ascii")
        this.printOutput()
        assert rc == 16
        loadFile(basePath('rt', 'test', "TESTDMP5.TF1"), 'TF1')
        def expected = fileData.get('TF1').readLines()
        def actual   = extractProgramLogLines(fileData.get('LOG'))
        assert expected == actual, "TESTDMP5.LOG dump lines differ from TESTDMP5.TF1"
    }

    @Test
    void test_TESTECB1() {
        int rc = this.asmlg(basePath("rt", "test", "TESTECB1"), *options, "trace", "nostats")
        this.printOutput()
        assert rc == 0
        loadFile(basePath('rt', 'test', "TESTECB1.TF1"), 'TF1')
        loadFile(basePath('rt', 'test', "TESTECB1.TRE"), 'TRE')
        def expected = fileData.get('TF1').readLines()
        def path   = basePath('rt', 'test') + File.separator
        def actual = fileData.get('TRE').readLines().collect { it.replace(path, '<path>') }
        assert expected == actual, "TESTECB1.TRE trace data differ from TESTECB1.TF1"
    }

    @Test
    void test_TESTENV1() {
        env.put('sysut1', 'rt\\test\\TESTENV1.TF1') // looks like a path, but is just a meaningless string
        int rc = this.asmlg(basePath("rt", "test", "TESTENV1"), *options)
        this.printOutput()
        assert rc == 0
    }

    @Test
    void test_TESTEOF1() {
        this.env = [:]
        def srcFile = new File(basePath('rt', 'test', 'TESTEOF1.TF1'))
        def tmpFile = new File(basePath('rt', 'test', 'TESTEOF1.TMP'))
        tmpFile.withOutputStream { out ->
            srcFile.withInputStream { input -> out << input }
            out.write(0x1A) // Append X'1A' byte (EOF marker)
        }
        env.put('SYSUT1', basePath('rt', 'test', 'TESTEOF1.TMP'))
        env.put('SYSUT2', basePath('rt', 'test', 'TESTEOF1.OUT'))
        env.put('SYSOUT', basePath('rt', 'test', 'TESTEOF1.RPT'))
        int rc = this.asmlg(basePath('rt', 'test', 'TESTEOF1'), *options)
        this.printOutput()
        assert rc == 0
        assertSameContent(basePath('rt', 'test', 'TESTEOF1.OUT'),
                          basePath('rt', 'test', 'TESTEOF1.TF1'),
                          true,
                          'TESTEOF1.OUT')
        assertSameContent(basePath('rt', 'test', 'TESTEOF1.RPT'),
                          basePath('rt', 'test', 'TESTEOF1.TF3'),
                          true,
                          'TESTEOF1.RPT')
    }

    @Test
    void test_TESTEQU1() {
        int rc = this.asm(basePath("rt", "test", "TESTEQU1"), *options)
        this.printOutput()
        assert rc == 0
    }

    @Test
    void test_TESTEQU2() {
        int rc = this.asm(basePath("rt", "test", "TESTEQU2"), *options)
        this.printOutput()
        assert rc == 0
    }

    // rt1 = asmlg
    var rt1Options = ['bal', 'notiming', 'stats', *libs]
    // rt3 = mz390
    var rt3Options = ['noasm', 'bal', 'notiming', 'stats', *libs]
    // rt4 = mz390
    var rt4Options = ['bal', 'notiming', 'stats', *libs]
    // rt7 = asml + ez390
    var rt7AsmlOptions = ['bal', 'notiming', *libs]
    var rt7Ez390Options = ['notiming', 'stats', *libs]

    @Test
    void test_TESTERR1() {
        // rt3 = mz390
        int rc = this.mz390(basePath("rt", "test", "TESTERR1"), *rt3Options)
        this.printOutput()
        assert rc == 16
    }
    @Test
    void test_TESTERR2() {
        // rt4 = mz390
        int rc = this.mz390(basePath("rt", "test", "TESTERR2"), *rt4Options, 'ERR(0)')
        this.printOutput()
        assert rc == 12
    }
    @Test
    void test_TESTERR3() {
        // rt3 = mz390
        int rc = this.mz390(basePath("rt", "test", "TESTERR3"), *rt3Options)
        this.printOutput()
        assert rc == 12
    }
    @Test
    void test_TESTERR4() {
        int rc
        rc = this.asmlg(basePath("rt", "test", "TESTERR4"), 'bal', 'notiming', *libs)
        this.printOutput()
        assert rc == 16
        assert this.stdout =~ /TESTERR4 TEST INVALID DCBDSNAM CAUSING S013 ABEND/
        assert this.stdout =~ /EZ390E error\s{2}12 program aborting due to abend S013/
        assert this.fileData['LOG'] =~ /TESTERR4 TEST INVALID DCBDSNAM CAUSING S013 ABEND/
        assert this.fileData['LOG'] =~ /EZ390E error\s{2}12 program aborting due to abend S013/
    }
    @Test
    void test_TESTERR5() {
        // rt1 = asmlg
        int rc = this.asmlg(basePath("rt", "test", "TESTERR5"), *rt1Options)
        this.printOutput()
        assert rc == 0
    }
    @Test
    void test_TESTERR6() {
        // rt7 = asml + mz390
        int rc
        rc = this.asml(basePath("rt", "test", "TESTERR6"), *rt7AsmlOptions)
        assert rc == 0
        rc = this.ez390(basePath("rt", "test", "TESTERR6"), *rt7Ez390Options)
        this.printOutput()
        assert rc == 16
    }
    @Test
    void test_TESTERR7() {
        // rt7 = asml + mz390
        this.env = ['TESTERR7': 'afile.txt']
        int rc
        rc = this.asml(basePath("rt", "test", "TESTERR7"), *rt7AsmlOptions)
        assert rc == 0
        rc = this.ez390(basePath("rt", "test", "TESTERR7"), *rt7Ez390Options)
        this.printOutput()
        assert rc == 16
        assert this.stdout =~ /TESTERR7 TEST MISSING DDNAME AND NO SYNAD ERROR/
        assert this.stdout =~ /EZ390E error\s{2}12 program aborting due to abend S013/
        assert this.fileData['LOG'] =~ /TESTERR7 TEST MISSING DDNAME AND NO SYNAD ERROR/
        assert this.fileData['LOG'] =~ /EZ390E error\s{2}12 program aborting due to abend S013/
    }
    @Test
    void test_TESTERR8() {
        // rt3 = mz390
        int rc = this.mz390(basePath("rt", "test", "TESTERR8"), *rt3Options)
        this.printOutput()
        assert rc == 12
    }
    @Test
    void test_TESTERR9() {
        // rt3 = mz390
        int rc = this.mz390(basePath("rt", "test", "TESTERR9"), *rt3Options)
        this.printOutput()
        assert rc == 16
    }
    @Test
    void test_TESTERRA() {
        // rt4 = mz390
        int rc = this.mz390(basePath("rt", "test", "TESTERRA"), 'CHKMAC(2)', *rt4Options)
        this.printOutput()
        assert rc == 16
    }
}
