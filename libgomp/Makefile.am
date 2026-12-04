## Process this file with automake to produce Makefile.in

AUTOMAKE_OPTIONS = info-in-builddir
ACLOCAL_AMFLAGS = -I .. -I ../config
SUBDIRS = testsuite

## May be used by toolexeclibdir.
gcc_version := $(shell @get_gcc_base_ver@ $(top_srcdir)/../gcc/BASE-VER)

config_path = @config_path@
search_path = $(addprefix $(top_srcdir)/config/, $(config_path)) $(top_srcdir) \
	      $(top_srcdir)/../include

fincludedir = $(libdir)/gcc/$(target_alias)/$(gcc_version)$(MULTISUBDIR)/finclude
libsubincludedir = $(libdir)/gcc/$(target_alias)/$(gcc_version)/include

vpath % $(strip $(search_path))

AM_CPPFLAGS = $(addprefix -I, $(search_path))
AM_CFLAGS = $(XCFLAGS)
# Provided by GCC_LIBSTDCXX_RAW_CXX_FLAGS, letting us include libstdc++ headers
# even with raw_cxx.
AM_CXXFLAGS = $(LIBSTDCXX_RAW_CXX_CXXFLAGS)
AM_CXXFLAGS += $(XCFLAGS)
AM_CXXFLAGS += -std=gnu++23
AM_CXXFLAGS += -fno-exceptions
AM_CXXFLAGS += -fno-rtti
AM_LDFLAGS = $(XLDFLAGS) $(SECTION_LDFLAGS) $(OPT_LDFLAGS)

toolexeclib_LTLIBRARIES = libgomp.la
nodist_toolexeclib_HEADERS = libgomp.spec

if LIBGOMP_BUILD_VERSIONED_SHLIB
# -Wc is only a libtool option.
comma = ,
PREPROCESS = $(subst -Wc$(comma), , $(COMPILE)) -E

libgomp.ver: $(top_srcdir)/libgomp.map
	$(EGREP) -v '#(#| |$$)' $< | \
	  $(PREPROCESS) -P -include config.h - > $@ || (rm -f $@ ; exit 1)

if LIBGOMP_BUILD_VERSIONED_SHLIB_GNU
libgomp_version_script = -Wl,--version-script,libgomp.ver
libgomp_version_dep = libgomp.ver
endif
if LIBGOMP_BUILD_VERSIONED_SHLIB_SUN
libgomp_version_script = -Wl,-M,libgomp.ver-sun
libgomp_version_dep = libgomp.ver-sun
libgomp.ver-sun : libgomp.ver \
		$(top_srcdir)/../contrib/make_sunver.pl \
		$(libgomp_la_OBJECTS) $(libgomp_la_LIBADD)
	perl $(top_srcdir)/../contrib/make_sunver.pl \
	  libgomp.ver \
	  $(libgomp_la_OBJECTS) $(libgomp_la_LIBADD) \
	 > $@ || (rm -f $@ ; exit 1)
endif
else
libgomp_version_script =
libgomp_version_dep =
endif

libgomp_version_info = -version-info $(libtool_VERSION)
if ENABLE_DARWIN_AT_RPATH
libgomp_darwin_rpath = -Wc,-nodefaultrpaths
libgomp_darwin_rpath += -Wl,-rpath,@loader_path
endif
libgomp_la_LDFLAGS = $(libgomp_version_info) $(libgomp_version_script) \
        $(lt_host_flags) $(libgomp_darwin_rpath)
libgomp_la_LIBADD =
libgomp_la_DEPENDENCIES = $(libgomp_version_dep)
libgomp_la_LINK = $(LINK) $(libgomp_la_LDFLAGS)

libgomp_la_SOURCES = alloc.cc atomic.cc barrier.cc critical.cc env.cc error.cc \
	icv.cc icv-device.cc iter.cc iter_ull.cc loop.cc loop_ull.cc \
	ordered.cc parallel.cc scope.cc sections.cc single.cc task.cc team.cc \
	work.cc lock.cc mutex.cc numa.cc proc.cc sem.cc bar.cc ptrlock.cc \
	time.cc fortran.cc affinity.cc target.cc splay-tree.cc \
	libgomp-plugin.cc oacc-parallel.cc oacc-host.cc oacc-init.cc \
	oacc-mem.cc oacc-async.cc oacc-plugin.cc oacc-cuda.cc \
	priority_queue.cc affinity-fmt.cc teams.cc allocator.cc \
	simple-allocator.cc oacc-profiling.cc oacc-target.cc \
	target-indirect.cc target-cxa-dso-dtor.cc \
	oacc-profiling-acc_register_library.cc

if LIBGOMP_OMPT_SUPPORT
libgomp_la_SOURCES += ompt.cc
endif

include $(top_srcdir)/plugin/Makefrag.am

if USE_FORTRAN
libgomp_la_SOURCES += openacc.f90
endif

nodist_noinst_HEADERS = libgomp_f.h
nodist_libsubinclude_HEADERS = omp.h openacc.h acc_prof.h
if LIBGOMP_OMPT_SUPPORT
nodist_libsubinclude_HEADERS += omp-tools.h
endif

if USE_FORTRAN
nodist_finclude_HEADERS = omp_lib.h omp_lib.f90 omp_lib.mod omp_lib_kinds.mod \
	openacc_lib.h openacc.f90 openacc.mod openacc_kinds.mod
endif

LTLDFLAGS = $(shell $(SHELL) $(top_srcdir)/../libtool-ldflags $(LDFLAGS))

# libgomp's implementation language is C++, but doesn't link against libstdc++.
# Therefore, use C-style '--tag CC', '$(CCLD)' here, which avoids having to
# jump through hoops in order to patch '-lstdc++' out of libtool 'postdeps' of
# a C++-style link.
# See also 'plugin/Makefrag.am:libgomp_plugin_LINK'.
LINK = $(LIBTOOL) --tag CC $(AM_LIBTOOLFLAGS) $(LIBTOOLFLAGS) --mode=link \
	$(CCLD) $(AM_CFLAGS) $(CFLAGS) $(AM_LDFLAGS) $(LTLDFLAGS) -o $@

omp_lib_kinds.mod: omp_lib.mod
	:
openacc_kinds.mod: openacc.mod
	:
openacc.mod: openacc.lo
	:
%.mod: %.f90
	$(FC) $(FCFLAGS) -cpp -fopenmp -fsyntax-only -Wno-c-binding-type $<
fortran.lo: libgomp_f.h
fortran.o: libgomp_f.h
env.lo: libgomp_f.h
env.o: libgomp_f.h


# Automake Documentation:
# If your package has Texinfo files in many directories, you can use the
# variable TEXINFO_TEX to tell Automake where to find the canonical
# `texinfo.tex' for your package. The value of this variable should be
# the relative path from the current `Makefile.am' to `texinfo.tex'.
TEXINFO_TEX   = ../gcc/doc/include/texinfo.tex

# Defines info, dvi, pdf and html targets
MAKEINFOFLAGS = -I $(srcdir)/../gcc/doc/include
info_TEXINFOS = libgomp.texi

# AM_CONDITIONAL on configure option --generated-files-in-srcdir
if GENINSRC
STAMP_GENINSRC = stamp-geninsrc
else
STAMP_GENINSRC =
endif

# AM_CONDITIONAL on configure check ACX_CHECK_PROG_VER([MAKEINFO])
if BUILD_INFO
STAMP_BUILD_INFO = stamp-build-info
else
STAMP_BUILD_INFO =
endif


all-local: $(STAMP_GENINSRC)

stamp-geninsrc: libgomp.info
	cp -p $(top_builddir)/libgomp.info $(srcdir)/libgomp.info
	@touch $@

libgomp.info: $(STAMP_BUILD_INFO)

stamp-build-info: libgomp.texi
	$(MAKEINFO) $(AM_MAKEINFOFLAGS) $(MAKEINFOFLAGS) -I $(srcdir) -o libgomp.info $(srcdir)/libgomp.texi
	@touch $@


CLEANFILES = $(STAMP_GENINSRC) $(STAMP_BUILD_INFO)
MAINTAINERCLEANFILES = $(srcdir)/libgomp.info

# Helper target, to rebuild ompt-emit-stubs.h
.PHONY: regenerate-emit-stubs
regenerate-emit-stubs:
	python3 $(top_srcdir)/gen-emit-stubs.py $(top_srcdir) \
		$(top_srcdir)/ompt-emit-stubs-data.yml \
		> ompt-emit-stubs.h.t
	mv ompt-emit-stubs.h.t $(top_srcdir)/ompt-emit-stubs.h

# target overrides
-include $(tmake_file)

include $(top_srcdir)/../multilib.am
