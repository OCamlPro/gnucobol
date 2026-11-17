#
# Makefile gnucobol/tests
#
# Copyright (C) 2003-2012, 2014-2019, 2022-2026 Free Software Foundation, Inc.
# Written by Keisuke Nishida, Roger While, Simon Sobisch
#
# This file is part of GnuCOBOL.
#
# The GnuCOBOL compiler is free software: you can redistribute it
# and/or modify it under the terms of the GNU General Public License
# as published by the Free Software Foundation, either version 3 of the
# License, or (at your option) any later version.
#
# GnuCOBOL is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with GnuCOBOL.  If not, see <https://www.gnu.org/licenses/>.

SUBDIRS = cobol85

AUTOM4TE = @AUTOM4TE@
AUTOTEST = $(AUTOM4TE) --language=autotest

TESTSUITE = $(srcdir)/testsuite
TESTSUITE_MANUAL = $(srcdir)/testsuite_manual

dist_noinst_SCRIPTS = $(TESTSUITE) $(TESTSUITE_MANUAL) \
	perf_stat.sh perf_record.sh perf_aggregate.sh

testsuite_sources = \
	testsuite.src/used_binaries.at \
	testsuite.src/configuration.at \
	testsuite.src/syn_copy.at \
	testsuite.src/syn_definition.at \
	testsuite.src/syn_file.at \
	testsuite.src/syn_functions.at \
	testsuite.src/syn_literals.at \
	testsuite.src/syn_misc.at \
	testsuite.src/syn_move.at \
	testsuite.src/syn_multiply.at \
	testsuite.src/syn_occurs.at \
	testsuite.src/syn_oo.at \
	testsuite.src/syn_redefines.at \
	testsuite.src/syn_refmod.at \
	testsuite.src/syn_reportwriter.at \
	testsuite.src/syn_screen.at \
	testsuite.src/syn_set.at \
	testsuite.src/syn_subscripts.at \
	testsuite.src/syn_value.at \
	testsuite.src/listings.at \
	testsuite.src/run_accept.at \
	testsuite.src/run_extensions.at \
	testsuite.src/run_file.at \
	testsuite.src/run_functions.at \
	testsuite.src/run_fundamental.at \
	testsuite.src/run_initialize.at \
	testsuite.src/run_misc.at \
	testsuite.src/run_ml.at \
	testsuite.src/run_refmod.at \
	testsuite.src/run_reportwriter.at \
	testsuite.src/run_returncode.at \
	testsuite.src/run_subscripts.at \
	testsuite.src/data_binary.at \
	testsuite.src/data_display.at \
	testsuite.src/data_packed.at \
	testsuite.src/data_pointer.at \
	testsuite.src/backcomp.at \
	testsuite.src/numeric-dump.cob \
	testsuite.src/numeric-display.cob \
	testsuite.src/file-sharing.cob \
	testsuite.src/file-sharing-2.cob

testsuite_manual_sources = \
	testsuite.src/run_manual_screen.at

EXTRA_DIST = $(srcdir)/package.m4 \
	$(srcdir)/testsuite.at $(srcdir)/testsuite_manual.at \
	$(srcdir)/valgrind.supp $(srcdir)/lsan.supp \
	$(testsuite_sources) $(testsuite_manual_sources)

DISTCLEANFILES = atconfig

# rule included in the check-target by automake
check-local: prereq-testsuite
	@GNUCOBOL_TEST_LOCAL=""  $(TESTSUITE) $(TESTSUITEFLAGS) || (rm -f testsuite.dir/at-job-fifo; exit 1)
	@rm -f testsuite.dir/at-job-fifo

# rule included in the "standard" target "installcheck" to run tests from the final install location, intended for post-install verification
installcheck-local:
	@echo " WARNING: currently no support for installcheck"
#	TODO: needs additional work to handle exec_prefix and friends (datadir, ...)
#	@GNUCOBOL_TEST_LOCAL="i" $(TESTSUITE) $(TESTSUITEFLAGS) || (rm -f testsuite.dir/at-job-fifo; exit 1)
#	@rm -f testsuite.dir/at-job-fifo

# special target to check with whatever is in PATH (uses, if exported COBC, COBCRUN, COBCRUN_DIRECT)
localcheck: prereq-testsuite
	@GNUCOBOL_TEST_LOCAL="1" $(TESTSUITE) $(TESTSUITEFLAGS) || (rm -f testsuite.dir/at-job-fifo; exit 1)
	@rm -f testsuite.dir/at-job-fifo

prereq-testsuite: $(TESTSUITE) atlocal
	@rm -rf testsuite.dir

prereq-manual: $(TESTSUITE_MANUAL) atlocal run_prog_manual.sh
	@rm -rf testsuite_manual.dir

clean-local:
	rm -rf *.dir *.log *.out valgrind callgrind perf rr fprof

checkmanual: prereq-manual
	@$(TESTSUITE_MANUAL) $(TESTSUITEFLAGS) || (rm -f testsuite_manual.dir/at-job-fifo; exit 1)
	@rm -f testsuite_manual.dir/at-job-fifo

# targets that are only logical targets instead of files
.PHONY: test checkall checkmanual localcheck \
	prereq-check prereq-testsuite prereq-manual

test: atlocal
	@test "x$(PERL)" != x \
		|| (echo "Error: perl was not found during configure, set PERL to a working binary" && false)
	@echo testing for perl \"$(PERL)\" && $(PERL) -v 1>/dev/null \
		|| (echo "Error: could not execute $(PERL)" && false)
	@cd cobol85 && $(MAKE) $(AM_MAKEFLAGS) test

checkall: check test

$(srcdir)/package.m4: $(top_srcdir)/configure.ac
	@echo "creating $(srcdir)/package.m4"
	@{								   \
	  echo '# Signature of the current package.';			   \
	  echo 'm4_define([AT_PACKAGE_NAME],	  [@PACKAGE_NAME@])';	   \
	  echo 'm4_define([AT_PACKAGE_TARNAME],	  [@PACKAGE_TARNAME@])';   \
	  echo 'm4_define([AT_PACKAGE_VERSION],	  [@PACKAGE_VERSION@])';   \
	  echo 'm4_define([AT_PACKAGE_STRING],	  [@PACKAGE_STRING@])';    \
	  echo 'm4_define([AT_PACKAGE_BUGREPORT], [@PACKAGE_BUGREPORT@])'; \
	  echo 'm4_define([AT_PACKAGE_URL],       [@PACKAGE_URL@])'; \
	} > $(srcdir)/package.m4

# note: we do kind of experimental adjustment in the testsuite,
# to export at_group for external tools / runtime translation
$(TESTSUITE): $(testsuite_sources) $(srcdir)/package.m4 $(srcdir)/testsuite.at
	tmp1=$@.$$$$.tmp; tmp2=$@.$$$$.2.tmp; \
	trap 'rm -f "$$tmp1" "$$tmp2"' 0; \
	trap 'exit 1' 1 2 13 15; \
	$(AUTOTEST) -I $(srcdir) -I $(srcdir)/testsuite.src \
	    -o "$$tmp1" $(srcdir)/testsuite.at && \
	$(SED) -e 's/\. "[$$]at_test_source"/export at_group \&\& . "$$at_test_source"/g' \
	    "$$tmp1" > "$$tmp2" && \
	chmod +x "$$tmp2" && \
	mv -f "$$tmp2" $@

$(TESTSUITE_MANUAL): $(testsuite_manual_sources) $(srcdir)/package.m4 $(srcdir)/testsuite_manual.at
	tmp1=$@.$$$$.tmp; tmp2=$@.$$$$.2.tmp; \
	trap 'rm -f "$$tmp1" "$$tmp2"' 0; \
	trap 'exit 1' 1 2 13 15; \
	$(AUTOTEST) -I $(srcdir) -I $(srcdir)/testsuite.src \
	    -o "$$tmp1" $(srcdir)/testsuite_manual.at && \
	$(SED) -e 's/\. "[$$]at_test_source"/export at_group \&\& . "$$at_test_source"/g' \
	    "$$tmp1" > "$$tmp2" && \
	chmod +x "$$tmp2" && \
	mv -f "$$tmp2" $@
