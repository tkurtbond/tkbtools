##############################################################################
#### Makefile -- makefile for my tools.  
##############################################################################
### $Id: Makefile 1.8 Wed, 03 Apr 2002 20:16:32 -0500 tkb $
### 
### The scripts in ~/local/bin are in this directory
### and installed in ~/local/bin by this Makefile.
##############################################################################

include .what-sys.dat

CP=cp
RM=rm

## The things that differ from Unix to Windows NT.
#OPSYS=unix
ifeq ($(OPSYS),UNIX)
EXE=
OBJ=o
else
EXE=.exe
OBJ=obj
endif

BINDIR=~/local/bin

.PHONEY: clean tidy realclean zipit

$(BINDIR)/% : %
	$(CP) $< $@

$(BINDIR)/% : NetBSD/%
	$(CP) $< $@

$(BINDIR)/% : Linux/%
	$(CP) $< $@

%.cmo: %.ml
	$(OCAMLC) $(OCAMLCFLAGS) -c $<

%.cmi: %.mli
	$(OCAMLC) $(OCAMLCFLAGS) -c $<

%.ml: %.mll
	ocamllex $<


# There is a C implementation of ordinalday in ../Src which gets installed.

SCRIPTS= \
	accumulate \
	apply-to \
	atla-VMs \
	blank-swayidle \
	bldmyblog \
	blogbot \
	books-per-day \
	book-print \
	book-signatures \
	BSD-VMs-shutdown \
	BSD-VMs-startup \
	check-eggs \
	check-stuff \
	code2pandoc \
	collapse \
	color \
	combine-dicts \
	context-depends \
	copy-to-minimal \
	count-books-read \
	count-eggs \
	cvs-update \
	darcs-inventory \
	dedos.py \
	delay-swayidle \
	demoji \
	deslash \
	devolvepdf \
	domail \
	do-text-mapper \
	ebook \
	embed-fonts \
	endsound \
	etags-oberon \
	export-tools \
	fg-backup-campaigns \
	filedate \
	filetime \
	fileurl \
	find-rst-footnotes \
	ftp-off \
	ftp-on \
	gensite.sh \
	getremotemail.sh \
	gfind-moddate \
	ghome \
	git-check-unison \
	git-main \
	git-needs-checkin \
	git-outofdate \
	git-setmeup \
	git-setup-repos \
	git-state \
	git-undo-last-commit \
	git-uptodate \
	gsave \
	gsave-screen \
	hatch-eggs \
	hero-designer \
	htmlindex.sh \
	hyphen-groff \
	i3save \
	incf \
	incf.py \
	instmyblog \
	ion-clients.sh \
	ion-eth0.sh \
	ion-ppp0.sh \
	kpdrop \
	kpsave \
	latex-depends \
	list-fixed-fonts.sh \
	list-mono-fonts \
	list-imports \
	list-my-macports \
	lnhere \
	logf \
	loop \
	lpbook \
	mac-unquarantine \
	machine-characteristics \
	map-d100 \
	mfcleanup \
	mikrotik-backup \
	mikrotik-generate-backup-commmands \
	mkignores \
	mpl-rename-mail \
	mplnas-sharedocs \
	mplnas-vaxtapes \
	mrp \
	music-report \
	my-local-capsule \
	mygitrepos \
	mzr \
	nikola-categories \
	nikola-install \
	nikola-roles \
	nikola-tags \
	nisttime \
	numsum \
	nsf \
	nsmail \
	nsremote \
	onwspace \
	op \
	osinfo \
	pbook \
	pddigest \
	pinentry-auto \
	prefix \
	print_vars.sh \
	printduplex-landscape-longedge \
	printduplex-landscape-shortedge \
	printduplex-portrait-longedge \
	printduplex-portrait-shortedge \
	printlongest \
	pslp \
	pstopcl \
	pybloxrst \
	pyvenv \
	ratstart \
	rmail \
	rst \
	rst-depends \
	rst-lists-latex \
	rst-names \
	rstfrag \
	rstfrag2html \
	rstfragtxt \
	run-chickadee \
	run-discord \
	run-duckling-run \
	run-fantasygrounds \
	run-nyxt \
	run-rmc-era \
	run-spotify \
	run-ytdn \
	save-consp-capsule \
	scream \
	search-sway-workspaces \
	setup-gerbil \
	signature-size \
	sgpod \
	showtzs \
	sort-backslash-words \
	sort-versions \
	sort-with-commas \
	sort-words \
	spotify-flatpack \
	ssh-wayvnc \
	ssh-xauth.sh \
	ssh2repo \
	sshenv \
	sshfs-to \
	sshgo \
	start-gpodder \
	start-sway \
	start-swayidle \
	start-wayvnc \
	start-wayvnc-later \
	sway-windows \
	strip-leading-hash \
	sum-bp \
	sum-cp \
	sum-sp \
	sumlines \
	swaysave \
	tarit \
	test-email.sh \
	tkb-sync \
	tkbgprinstall \
	tkbput.sh \
	totext \
	touch-stuff \
	troff-depends \
	uhome \
	unbuilt-programs \
	uncomment-caml \
	uncomment-perl \
	unpack-mail \
	unpack-mail.alt \
	unwrap-to-one \
	unwrap-paras \
	unwrap-paras-sed \
	usatime \
	uwork \
	vms-size \
	vtape-check \
	waybell \
	winbox-in-wine \
	worldographer \
	worldtime \
	wtitle \
	wscream \
	yearday \
	yl \
	# Nothing Here

HOME_SCRIPTS=\
	dofetchmail \
	ssh-ftp-green \
	start-ppp \
	stop-ppp \
	tryppp \
	# Nothing Here

OLD_SCRIPTS=\
	mmm-hotlist \
	mmm_hotlist \
	webramp \
	# Nothing Here

NETBSD_SCRIPTS=\
	NetBSD/setpkgpath.sh \
	NetBSD/open \
	# Nothing here

LINUX_SCRIPTS=\
	Linux/linux-active-wifi \
	Linux/linux-capabilities \
	Linux/linux-light \
	Linux/linux-loadkeys \
	Linux/linux-luks-close \
	Linux/linux-luks-create \
	Linux/linux-luks-open \
	Linux/linux-screen-resolutions \
	Linux/linux-set-consolefont \
	# Nothing here

NOT_INSTALLED_SCRIPTS=\
	build-ncurses-doc \
	build-ncurses-resources

EXES=
TEST_EXES=
NOTSRC=

all: $(SCRIPTS) $(EXES)

test_exes: $(TEST_EXES)





install: $(foreach e,$(SCRIPTS) $(EXES),$(BINDIR)/$(e))
install-home: $(foreach e,$(HOME_SCRIPTS),$(BINDIR)/$(e))
install-old: $(foreach e,$(OLD_SCRIPTS),$(BINDIR)/$(e))
install-netbsd: $(foreach e,$(NETBSD_SCRIPTS),$(BINDIR)/$(notdir $(e)))
install-linux: $(foreach e,$(LINUX_SCRIPTS),$(BINDIR)/$(notdir $(e)))



clean:
	-$(RM) *.cmo *.cmi *.$(OBJ) $(NOTSRC)

tidy:
	-$(RM) camlprim0.$(OBJ)

realclean: clean tidy
	-$(RM) $(EXES) $(TEST_EXES) *~

.what-sys.dat:
	what-sys

# End of Makefile
