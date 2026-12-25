# Makefile for yaze-ag

BUILD		= " (generic POSIX build)"

# CC must be an ANSI-C compiler
CC		= gcc
#CC		= x86_64-w64-mingw32-gcc
#CC		= clang
#CC		= ccache gcc

PREFIX		= /usr/local
#PREFIX		= $$HOME

#where you want the binaries and manual page
BINDIR		= $(DESTDIR)$(PREFIX)/bin
MANDIR		= $(DESTDIR)$(PREFIX)/share/man/man1
LIBDIR		= $(DESTDIR)$(PREFIX)/lib/yaze
SHARDIR		= $(DESTDIR)$(PREFIX)/share/yaze
DSKDIR		= $(LIBDIR)/disks
DOCDIR		= $(LIBDIR)/doc
DOCHTMLDIR	= $(LIBDIR)/doc_html

# für x64/x86
OPTIMIZE	= -O3  -march=native -mtune=native

# for clang x64/x86
#OPTIMIZE	= -O3 -funroll-loops -fvectorize -fslp-vectorize -march=native -mtune=native

# for Sparcv9
#OPTIMIZE	= -fast -xO5 -xtarget=ultra3 -xarch=sparcvis -m64

# for SSE2
#OPTIMIZE	= -O3 -msse2 -mfpmath=sse -march=native -mtune=native

# -DUSE_GNU_READLINE for command recall/editing and filename completion
# -DBGii_BUG works around a problem in Backgrounder II
# -DBIOS to build a CP/M bios and monitor program into the emulator
#  (see also YAZE_OBJS, below)
#
# -- The following options are new:
#
# -DMMU compiles support for MMU-switched memory and CP/M 3.1 extensions
# -DMMUTABLES=<val> sets the no of MMU tables (default 16)
# -DYAZEPAGESIZE=<val> sets the page size for every page pointer (default 4 KB)
#		(The MMUPAGEPOINTERS are generated automatically)
# -DSHOWMMU shows at start the MMU tables (will be defined if MMUTEST is def.)
# -DMMUTEST setup pages for 3000h - BFFFh to pages above 64K
#	    (-DSHOWMMU will be set and the MMU-Table 7 will be selected)
#	    (Only used unter CP/M 2.2. See README-1.20 for details)
#	    (DO NOT USE IT IF YOU WANT TO RUN CP/M 3.1 - THIS IS ONLY FOR TEST!)
#
# -DMEMSIZE=<val> sets size of memory in KBytes (default 64KB, with MMU: 512KB)
#
# -DBOOTSYS loads yaze-cpm3.boot at 0100H  instead of  yaze.boot (CP/M 2.2).
#	    yaze-cpm3.boot is idendical with A:CPM3.COM. Inside there is
#	    the CP/M 3.1 loader BOOTSYS.COM + CPM3.SYS (see BOOTSYS.Z80
#	    on drive P:). You can generate CPM3.COM with
#		"pip cpm3.com=bootsys.com,cpm3.sys".
#	    If BOOTSYS is given you can boot CP/M 2.2 (SUPERDOS) with
#		"yaze -l -1 -b yaze.boot".
#
# -DSHOWDRV shows the entries in @dtbl, the DPHs and the DPBs when CP/M 3.1
#	    starts or "mount.com" or "sys mount" is running.
# -DMULTIO  Use Multi-I/O disk transfere
# -DRWDEBUG Set the debug mode for read/write operations. If MULTIO is defined
#	    and multi sector count is set by the bdos the multi sector read
#	    and write will be displayed with "r" and "w". The rest will be
#	    displayed with ".". Reads/writes without multi sector count will
#	    be displayed with "R" and "W".
#
# -DUCSD    Set mode if you want to use UCSD-pascal version for CP/M.
#	    It was neccessary because UCSD-Pascal-System does not use the
#	    register B when it gives Sektor or Track to the BIOS. With this
#	    Flag only the Register C of BC is used in SETTRK & SETSEC. It
#	    was neccessary because yaze-ag crashes.
#
# --
# solaris2, freebsd and cygwin needs 
# linux needs -D_DEFAULT_SOURCE
#
OPTIONS	= -D_DEFAULT_SOURCE -D__EXTENSIONS__ -DBIOS -DMMU -DBOOTSYS -DMULTIO \
	  -DWITH_CRC32 # -DUSE_GNU_READLINE  # -DSHOWDRV

# Link with CP/M BIOS support,
YAZE_OBJS     = yaze.o mem_mmu.o simz80.o simz80_wts.o ytimer.o ybios.o \
		monitor.o keytran.o conin.o crc32.o

# or link as a naked Z80
#YAZE_OBJS    = yaze.o simz80.o io.o

# Keyboard translation test program
KT_OBJS       = keytest.o conin.o keytran.o nulrq.o

# -lreadline -lcurses -liberty if you defined USE_GNU_READLINE
#  (you don't need -liberty on linux or BSD systems)
#
#LIBS	      = -lreadline -lncurses
#LIBS	      = -lrt
LIBS	      =

# a bsd-like install program (/usr/ucb/install on Solaris2)
INSTALL	      = install


###### you should not need to change anything below this line ######
# CWARN	      = -ansi -pedantic -Wall -Wshadow \
#		-Wpointer-arith -Wnested-externs -Winline
CWARN	      = -pedantic -Wall -Wshadow \
		-Wpointer-arith -Wnested-externs -Winline \
		-Wno-unused-result
		# -Wno-attributes -Wno-char-subscripts -Wno-unused-variable

# CWARN	      = -ansi -Wall 
CFLAGS        =	$(CWARN) $(OPTIMIZE) $(OPTIONS) -DLIBDIR=\"$(LIBDIR)/\" \
		-DBUILD=\"$(BUILD)\"

SRCS	      = yaze.c mem_mmu.c simz80.c simz80_wts.c ytimer.c io.c ybios.c \
		monitor.c crc32.c crc32.h cdm.c \
		conin.c keytest.c keytran.c nulrq.c \
		chan.h ktt.h mem_mmu.h simz80.h yaze.h ybios.h ytypes.h \
		monitor.h ktt.z80 keycodes.z80

DOC	      = COPYING yaze.1 cdm.1 cpm.1 z80.1 ChangeLog \
		doc docfiles.txt install_doc.sh \
		doc_html docfiles_html.txt doc_cpmhelp_html.txt \
		install_doc_html.sh

TEST	      =	test/prelim.z80 test/zexlax.pl test/zexall.z80 test/zexdoc.z80 \
		test/prelim.com test/zexall.com test/zexdoc.com \
		test/savage.pas test/savage.com test/sys.azm test/sys.com \
		test/timex.com \
		TODO test.c md5 md5_V1.10 di

DISTRIB       =	Makefile \
		Makefile_solaris_cc-sparcv9 \
		Makefile_solaris_cc-x86_64 \
		Makefile_solaris_gcc-sparcv9 \
		Makefile_solaris_gcc-x86_64 \
		m2.ktt sample.ktt yaze.ktt \
		gen_windows yaze.bat .yazerc_winbinaries \
		.minttyrc md5summer.exe metapad.exe metapad.ini \
		simz80.pl .yazerc .yazerc_winbinaries yaze.boot $(SRCS) $(DOC) \
		yaze.in doc_ydskfiles.txt doc_ydskfiles_windows.txt \
		install_disks.sh \
		yaze-cpm3.boot \
		TODO yaze-ag.iss \
		yazedocu \
		copyydsk.sh \
		disksort # $(TEST)

.PHONY: all build genydsks

all: build
	@if [ -z "$$(find . -maxdepth 1 -name '*.ydsk' -type f -print -quit)" ]; then \
		$(MAKE) genydsks; \
	fi

build: yaze_bin cdm keytest crc32

yaze.sh:        yaze.in
		sed "s,@LIBDIR@,"$(LIBDIR)"," < $< > $@
		chmod +x $@

yaze_bin:	yaze.sh $(YAZE_OBJS)
		$(CC) $(CFLAGS) $(YAZE_OBJS) $(LIBS) -o $@
		ln -f -s yaze.sh yaze

crc32:		crc32.c crc32.h
		$(CC) $(CFLAGS) -D_AS_STANDALONE_APP -o $@ $<
		strip $@

keytest:	$(KT_OBJS)
		$(CC) $(CFLAGS) $(KT_OBJS) -o $@

#simz80.c:	simz80.pl
#		rm -f simz80.c
#		perl -w simz80.pl >simz80.c
#		chmod a-w simz80.c

cdm:		cdm.o crc32.o
		$(CC) $(CFLAGS) cdm.o crc32.o $(LIBS) -o $@

install:	all
		mkdir -p $(BINDIR)
		rm -rf $(LIBDIR)
		mkdir -p $(LIBDIR)
		mkdir -p $(MANDIR)
		$(INSTALL) -s -c -m 755 yaze_bin $(BINDIR)
		$(INSTALL) -s -c -m 755 cdm $(BINDIR)
		# $(INSTALL) -c -m 755 yaze $(BINDIR)
		cp yaze.sh $(BINDIR)/yaze
		cp yazedocu $(BINDIR)
		chmod 755 $(BINDIR)/yaze
		chmod 755 $(BINDIR)/yazedocu
		ln -f -s $(BINDIR)/yaze $(BINDIR)/cpm
		ln -f -s $(BINDIR)/yaze $(BINDIR)/z80
		$(INSTALL) -c -m 644 yaze-cpm3.boot $(LIBDIR)
		$(INSTALL) -c -m 644 yaze.boot $(LIBDIR)
		$(INSTALL) -c -m 644 m2.ktt $(LIBDIR)
		$(INSTALL) -c -m 644 sample.ktt $(LIBDIR)
		$(INSTALL) -c -m 644 yaze.ktt $(LIBDIR)
		$(INSTALL) -c -m 644 yaze.1 $(MANDIR)
		$(INSTALL) -c -m 644 cdm.1 $(MANDIR)
		$(INSTALL) -c -m 644 cpm.1 $(MANDIR)
		$(INSTALL) -c -m 644 z80.1 $(MANDIR)
		/bin/sh install_disks.sh $(DSKDIR)
		/bin/sh install_doc.sh $(DOCDIR)
		/bin/sh install_doc_html.sh $(DOCHTMLDIR)
		(cd $(LIBDIR); \
		rm -f md5 /tmp/md5.yaze-ag; \
		find . -type f -exec md5sum -b {} >>/tmp/md5.yaze-ag \; ; \
		mv /tmp/md5.yaze-ag MD5SUMS)

uninstall:
		rm -f $(BINDIR)/cdm
		rm -f $(BINDIR)/yaze_bin
		rm -f $(BINDIR)/yaze
		rm -f $(BINDIR)/yazedocu
		rm -f $(BINDIR)/cpm
		rm -f $(BINDIR)/z80
		rm -f $(MANDIR)/yaze.1
		rm -f $(MANDIR)/cdm.1
		rm -f $(MANDIR)/cpm.1
		rm -f $(MANDIR)/z80.1
		rm -rf $(LIBDIR)


md5:		$(DISTRIB)
		(P=`pwd`; D=`basename $$P`; \
			rm -f md5_$$D; \
			ls md5_y* >md5.list; \
			ls YAZE-AG-* >yaze-ag.list; \
			md5sum -b $(DISTRIB) `cat md5.list` \
						`cat yaze-ag.list` \
						`cat docfiles.txt` \
						`cat docfiles_html.txt` \
						`cat doc_ydskfiles.txt` \
			| grep -v 'md5_$$D' >md5_$$D; )
		#rm -f md5.list
		#rm -f yaze-ag.list

gendirs:	doc_ydskfiles.txt
		#rm -r disks
		mkdir -p disks
		for f in `cat doc_ydskfiles.txt`; \
		do \
			./copyydsk.sh $$f; \
		done

genydsks:	doc_ydskfiles.txt
		for f in `cat doc_ydskfiles.txt`; \
		do \
		    case $$f in \
			test.ydsk|pli14-agl.ydsk) \
				printf "create -b 16K -d 2047 -i 4096 $$f 64M" | ./cdm; \
				;; \
			*) \
				printf "create $$f 4M" | ./cdm; \
				;; \
		    esac; \
		    ./cdm $$f <disks/`basename $$f .ydsk`/copyback.cdm; \
		done

tar:		$(DISTRIB) md5
		ls md5_y* >md5.list
		ls YAZE-AG-* >yaze-ag.list
		ls *.ydsk >ydsk.list
		(P=`pwd`; D=`basename $$P`; cd ..; \
			for f in $(DISTRIB) `cat $$D/md5.list` `cat $$D/yaze-ag.list` `cat  $$D/ydsk.list`; \
				do echo $$D/$$f; done \
			| tar -T - -cf - | xz -9 >$$D/$$D.tar.xz)
		rm -f md5.list
		rm -f yaze-ag.list
		rm -f ydsk.list

# zum erzeugen der Windows Binaries für Inno-Setup
winbinaries:;	./gen_windows.sh

clean:;		rm -f *.o *~ core
		rm -f *.i *.s
		rm -f yaze yaze.sh crc32 cdm keytest yaze_bin
		rm -rf /cygdrive/c/winbinaries

distclean:	clean
		rm -f *.ydsk

#############################################
# PGO (Profile Guided Optimization) for YAZE-AG
#############################################

PGO_PROFILE = yaze.profdata
PGO_RAW     = default.profraw

# 1) Instrumented build (mit Profiling)
pgo-gen:	clean
	$(MAKE) CC=clang OPTIMIZE="-O2 -fprofile-instr-generate" yaze_bin

# 2) Profil sammeln (du führst das Binary selbst aus)
pgo-run:
	./yaze_bin

# 3) Profil zusammenführen
pgo-merge:
	llvm-profdata merge -output=$(PGO_PROFILE) $(PGO_RAW)

# 4) Finaler optimierter Build
pgo-build:	clean
	$(MAKE) CC=clang OPTIMIZE="-O3 -fprofile-instr-use=$(PGO_PROFILE)" yaze_bin

# Komfort-Target: alles in einem Rutsch
pgo-all: pgo-gen pgo-run pgo-merge pgo-build
	@echo "PGO-Build abgeschlossen: yaze_bin"

#############################################
# AutoFDO Optimierung für YAZE-AG
#############################################

AFDO_PROFILE = yaze.afdo.profdata
PERF_DATA    = perf.data

# 1) Build für Profilaufnahme (kein PIE, kein LTO, Debug-Symbole, Frame-Pointer)
afdo-gen:	clean
	$(MAKE) CC=clang OPTIMIZE="-O2 -g -fno-omit-frame-pointer -fno-pie -no-pie" yaze_bin

# 2) Profil sammeln (LBR aktiv!)
afdo-run:
	perf record -e cycles:u -j any,u -- ./yaze_bin

# 3) Profil konvertieren
afdo-merge:
	create_llvm_prof --binary=yaze_bin --out=$(AFDO_PROFILE) $(PERF_DATA)

# 4) Finaler optimierter Build mit AutoFDO
afdo-build:	clean
	$(MAKE) CC=clang OPTIMIZE="-O3 -fno-pie -no-pie -fno-omit-frame-pointer -fprofile-sample-use=$(AFDO_PROFILE)" yaze_bin

# Komfort-Target
afdo-all: afdo-gen afdo-run afdo-merge afdo-build
    @echo "AutoFDO Build abgeschlossen: yaze_bin"

yaze.o:		yaze.c simz80.h yaze.h mem_mmu.h ytypes.h
ybios.o:	ybios.c simz80.h yaze.h ybios.h mem_mmu.h ytypes.h ktt.h
mem_mmu.o:	mem_mmu.c mem_mmu.h simz80.h ytypes.h
simz80.o:	simz80.c simz80.h mem_mmu.h ytypes.h
simz80_wts.o:	simz80_wts.c simz80.h mem_mmu.h ytypes.h
ytimer.o:	ytimer.c ytypes.h
monitor.o:	monitor.c yaze.h ybios.h chan.h mem_mmu.h ytypes.h
crc32.o:	crc32.c crc32.h
keytran.o:	keytran.c ktt.h ytypes.h
conin.o:	conin.c ytypes.h ktt.h chan.h

keytest.o:	keytest.c ytypes.h ktt.h
nulrq.o:	nulrq.c

