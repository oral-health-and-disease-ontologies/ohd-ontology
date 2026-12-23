## Customize Makefile settings for OHD
##
## If you need to customize your Makefile, make
## changes here rather than in the main Makefile.
##
## Layout:
##   1. Global parameters
##   2. Testing
##   3. Release management / release artefacts
##   4. Ontology imports
##   5. Manually maintained mirrors and imports
##   6. Mirroring upstream ontologies
##   7. Helper functions (import, mirror, release, testing)
##
## Removing duplicate definitions from imports:
##   Some terms receive a definition (IAO:0000115) from several imports (e.g., BFO:0000015
##   'process' is defined in the BFO import, but also in ecto, ido, emro, etc.), which results
##   in duplicate definitions in the release. A term's definition should come from the ontology
##   that owns the term's namespace (e.g., BFO terms from the BFO import), so the definitions
##   supplied by the other imports are removed when those imports are built.
##
##   How it works:
##     1. imports/<name>_remove_definitions.txt lists (one per line) the terms whose
##        definitions are removed from <name>_import.owl.
##     2. The file is added as the last prerequisite of the import rule, e.g.:
##          $(IMPORTDIR)/ogms_import.owl: $(MIRRORDIR)/ogms.owl $(IMPORTDIR)/ogms_terms.txt $(IMPORTDIR)/ogms_remove_definitions.txt
##        so the import is rebuilt when the file changes.
##     3. Every import function ends with annotate-import, which passes any
##        *_remove_definitions.txt prerequisite to remove-import-definitions. That function adds
##          remove --term-file <file> --term IAO:0000115 --axioms annotation
##                 --signature true --trim false --preserve-structure false
##        to the ROBOT command. Imports without the prerequisite are not changed.
##
##   Notes:
##     - ROBOT only removes a definition if every entity in the axiom is in the term set. If a
##       definition has axiom annotations (e.g., oboInOwl:hasDbXref), the annotation property
##       must also be listed in the file (see ecto, pain, uberon). Plain annotations with that
##       property on the listed terms are removed as well (e.g., xrefs on RO:0002131 in pain).
##     - Axiom annotations with IRI values cannot be targeted this way, so ido first drops the
##       BFO axiom ids (IAO:0010000) using the extra-commands parameter of filter-import.
##     - To add an import: create imports/<name>_remove_definitions.txt and add it to the end of
##       the import rule's prerequisites. Refresh it with: make no-mirror-refresh-<name>
##     - Definitions in hand-maintained files (ohd-edit.owl, components/dental_material.owl,
##       manually maintained imports) are not handled by this; edit those files directly.

# ----------------------------------------
# Global parameters
# ----------------------------------------
# these can be overwritten on the command line (e.g., make IMP=false ...)

IMP=true # Global parameter to bypass import generation
MIR=true # Global parameter to bypass mirror generation
IMP_LARGE=true # Global parameter to bypass handling of large imports

# empty target used for forcing a rule to run
FORCE: ;

# ----------------------------------------
# Testing
# ----------------------------------------

.PHONY: elk_test
# HERMIT takes a long time to run and causes a heap space error with github actions
# So, setting up a test that uses ELK
elk_test: elk_reason_test sparql_test robot_reports $(REPORTDIR)/validate_profile_owl2dl_$(ONT).owl.txt
	@echo "** Finished running all tests successfully. **"

.PHONY: elk_test_fast
# runs elk_test w/o cheking import checks (i.e., $(MAKE) IMP=false PAT=false COMP=false MIR=false)
elk_test_fast:
	$(MAKE_FAST) elk_test

.PHONY: reason_test
# run reasoning test using HermiT
reason_test: $(EDIT_PREPROCESSED)
	$(call reason-test,$<,HERMIT)

.PHONY: elk_reason_test
# run reasoning test using ELK
elk_reason_test: $(EDIT_PREPROCESSED)
	$(call reason-test,$<,ELK)

# ----------------------------------------
# Release management
# ----------------------------------------

prepare_release: custom_reports all_assets
# @tmp_release_assets="$(patsubst %, $(RELEASEDIR)/%, $(RELEASE_ASSETS))"; \
# for f in $$tmp_release_assets; do \
# 	case "$$f" in \
# 		*.tsv) continue ;; \
# 	esac; \
# 	$(call remove-obsolete-class,$$f); \
# done

	$(ROBOT) report -i $(ONT).owl $(REPORT_LABEL) $(REPORT_PROFILE_OPTS) \
					--fail-on $(REPORT_FAIL_ON) \
					--base-iri $(URIBASE)/OHD_ \
					--base-iri $(URIBASE)/ohd \
					--print 5 \
					-o $(REPORTDIR)/$(SRC)-obo-report.tsv

	rsync -R $(RELEASE_ASSETS) $(RELEASEDIR) &&\
	rm -f $(CLEANFILES) &&\
	echo "Release files are now in $(RELEASEDIR) - now you should commit, push and make a release \
        on your git hosting site such as GitHub or GitLab"

.PHONY: all_assets
all_assets: $(ASSETS)
	@echo "\n ** Finished building all assets successfully. $(ASSETS) ** \n"

# ----------------------------------------
# Release artifacts
# ----------------------------------------

# in the ohd.owl release we need to delete the language tags to remove duplicate annotations
# the "rdfs:isDefinedBy" annotation is also removed from the release version of ohd.owl
# (both of these are done when $(EDIT_PREPROCESSED) is built, see below)
$(EDIT_PREPROCESSED): $(SRC) $(SPARQLDIR)/strip-language-tags.ru $(SPARQLDIR)/remove-ohd-defined-by.ru
	$(ROBOT) \
		query --input $< --update $(word 2, $^) \
		query --update $(word 3, $^) \
		convert --format ofn --output $@

# applied to every release artefact (base, full, non-classified)
SHARED_ROBOT_COMMANDS = query \
	--update $(SPARQLDIR)/strip-language-tags.ru \
	--update $(SPARQLDIR)/remove-ohd-defined-by.ru \
	--update $(SPARQLDIR)/remove-duplicate-definitions.ru

# base and full are reasoned with HermiT (ELK for reduce), inferred axioms are annotated
# and duplicate inferred axioms are excluded
$(ONT)-base.owl: $(EDIT_PREPROCESSED) $(OTHER_SRC) $(IMPORT_FILES)
	$(ROBOT_RELEASE_IMPORT_MODE) \
	reason --reasoner HERMIT \
		--equivalent-classes-allowed asserted-only \
		--exclude-tautologies structural \
		--exclude-duplicate-axioms true \
		--annotate-inferred-axioms True \
	relax \
	reduce -r ELK \
	remove --base-iri $(URIBASE)/OHD --axioms external --preserve-structure false --trim false \
	$(SHARED_ROBOT_COMMANDS) \
	annotate --link-annotation http://purl.org/dc/elements/1.1/type http://purl.obolibrary.org/obo/IAO_8000001 \
		--ontology-iri $(ONTBASE)/$@ $(ANNOTATE_ONTOLOGY_VERSION) \
		--output $@.tmp.owl && mv $@.tmp.owl $@

$(ONT)-full.owl: $(EDIT_PREPROCESSED) $(OTHER_SRC) $(IMPORT_FILES)
	$(ROBOT_RELEASE_IMPORT_MODE) \
		reason --reasoner HERMIT \
				--annotate-inferred-axioms true \
				--exclude-duplicate-axioms true \
				--equivalent-classes-allowed asserted-only \
				--exclude-tautologies structural \
		relax \
		reduce -r ELK \
		$(SHARED_ROBOT_COMMANDS) annotate --ontology-iri $(ONTBASE)/$@ $(ANNOTATE_ONTOLOGY_VERSION) --output $@.tmp.owl && mv $@.tmp.owl $@

$(ONT).owl: $(ONT)-full.owl
	@echo "\n** building $@ **"
	$(ROBOT) \
		annotate -i $< \
			--ontology-iri $(URIBASE)/$@ \
			--version-iri $(ONTBASE)/releases/$(VERSION)/$@ \
			--annotation owl:versionInfo $(VERSION) \
		reduce \
		convert -o $@.tmp.owl && \
		$(call remove-obsolete-class,$@.tmp.owl) && \
		mv $@.tmp.owl $@

# ----------------------------------------
# Ontology imports
# ----------------------------------------
# Each import is built by one of the import functions defined in the
# "Helper functions" section at the bottom of this file:
#   filter-import        - ROBOT filter: "annotations self ancestors"
#   bot-import           - ROBOT extract: BOT module
#   mireot-import        - ROBOT extract: MIREOT (optional upper term)
#   branch-mireot-import - ROBOT extract: MIREOT branch, then MIREOT lower terms
# All functions remove deprecated terms, add rdfs:isDefinedBy, set the
# ontology/version IRIs, and write the import in OFN.
# Imports are only rebuilt when IMP=true.

.PRECIOUS: $(IMPORTDIR)/%_import.owl

# ---- filter imports ----

$(IMPORTDIR)/mf_import.owl: $(MIRRORDIR)/mf.owl $(IMPORTDIR)/mf_terms.txt $(IMPORTDIR)/mf_remove_definitions.txt
	$(call filter-import,$@,$<,$(word 2, $^))

# ido: drop BFO axiom ids (IAO:0010000) on axioms so the BFO definitions supplied by ido can be removed
$(IMPORTDIR)/ido_import.owl: $(MIRRORDIR)/ido.owl $(IMPORTDIR)/ido_terms.txt $(IMPORTDIR)/ido_remove_definitions.txt
	$(call filter-import,$@,$<,$(word 2, $^),remove --select complement --drop-axiom-annotations IAO:0010000)

$(IMPORTDIR)/pato_import.owl: $(MIRRORDIR)/pato.owl $(IMPORTDIR)/pato_terms.txt $(IMPORTDIR)/pato_remove_definitions.txt
	$(call filter-import,$@,$<,$(word 2, $^))

$(IMPORTDIR)/ogms_import.owl: $(MIRRORDIR)/ogms.owl $(IMPORTDIR)/ogms_terms.txt $(IMPORTDIR)/ogms_remove_definitions.txt
	$(call filter-import,$@,$<,$(word 2, $^))

$(IMPORTDIR)/omrse_import.owl: $(MIRRORDIR)/omrse.owl $(IMPORTDIR)/omrse_terms.txt $(IMPORTDIR)/omrse_remove_definitions.txt
	$(call filter-import,$@,$<,$(word 2, $^))

# uberon: also remove unneeded NCBI Taxon terms
$(IMPORTDIR)/uberon_import.owl: $(MIRRORDIR)/uberon.owl $(IMPORTDIR)/uberon_terms.txt $(IMPORTDIR)/uberon_remove_definitions.txt
	$(call filter-import,$@,$<,$(word 2, $^),remove --select "<http://purl.obolibrary.org/obo/NCBITaxon_*>")

# ---- BOT imports ----

$(IMPORTDIR)/emro_import.owl: $(MIRRORDIR)/emro.owl $(IMPORTDIR)/emro_terms.txt $(IMPORTDIR)/emro_remove_definitions.txt
	$(call bot-import,$@,$<,$(word 2, $^))

$(IMPORTDIR)/pain_import.owl: $(MIRRORDIR)/pain.owl $(IMPORTDIR)/pain_terms.txt $(IMPORTDIR)/pain_remove_definitions.txt
	$(call bot-import,$@,$<,$(word 2, $^))

# ---- MIREOT imports ----

# ro and ohmi: only deprecated *classes* are removed before the extract
$(IMPORTDIR)/ro_import.owl: $(MIRRORDIR)/ro.owl $(IMPORTDIR)/ro_terms.txt
	$(call mireot-import,$@,$<,$(word 2, $^),,classes)

$(IMPORTDIR)/ohmi_import.owl: $(MIRRORDIR)/ohmi.owl $(IMPORTDIR)/ohmi_terms.txt $(IMPORTDIR)/ohmi_remove_definitions.txt
	$(call mireot-import,$@,$<,$(word 2, $^),,classes)

# iao: upper term is BFO:0000031 (generically dependent continuant)
$(IMPORTDIR)/iao_import.owl: $(MIRRORDIR)/iao.owl $(IMPORTDIR)/iao_terms.txt
	$(call mireot-import,$@,$<,$(word 2, $^),BFO:0000031)

# ecto: upper term is ExO_0000002 (exposure stressor)
$(IMPORTDIR)/ecto_import.owl: $(MIRRORDIR)/ecto.owl $(IMPORTDIR)/ecto_terms.txt $(IMPORTDIR)/ecto_remove_definitions.txt
	$(call mireot-import,$@,$<,$(word 2, $^),http://purl.obolibrary.org/obo/ExO_0000002)

# go: upper term is GO_0008150 (biological process)
$(IMPORTDIR)/go_import.owl: $(MIRRORDIR)/go.owl $(IMPORTDIR)/go_terms.txt
	$(call mireot-import,$@,$<,$(word 2, $^),http://purl.obolibrary.org/obo/GO_0008150)

# ---- MIREOT branch imports ----
# note: envo and chebi are imported by components/dental_material.owl

# envo: branch from BFO:0000001 (entity)
$(IMPORTDIR)/envo_import.owl: $(MIRRORDIR)/envo.owl $(IMPORTDIR)/envo_terms.txt $(IMPORTDIR)/envo_remove_definitions.txt
	$(call branch-mireot-import,$@,$<,$(word 2, $^),BFO:0000001)

# chebi: branch from CHEBI:24431 (chemical entity); uses the gzipped mirror
$(IMPORTDIR)/chebi_import.owl: $(MIRRORDIR)/chebi.owl.gz $(IMPORTDIR)/chebi_terms.txt
	$(call branch-mireot-import,$@,$<,$(word 2, $^),CHEBI:24431)

# ---- other imports ----

# omo: annotation properties only (all classes are removed)
$(IMPORTDIR)/omo_import.owl: $(MIRRORDIR)/omo.owl $(IMPORTDIR)/omo_remove_definitions.txt
	if [ $(IMP) = true ]; then \
		$(ROBOT) \
			remove \
				--input $< \
				--select "owl:deprecated='true'^^xsd:boolean" \
			remove \
				--select classes \
			$(call annotate-import,$@); fi

# experimental: STAR module of OBI (not part of IMPORTS)
$(IMPORTDIR)/obi_import_test.owl: $(MIRRORDIR)/obi.owl $(IMPORTDIR)/obi_terms.txt
	if [ $(IMP) = true ]; then \
		$(ROBOT) \
			remove \
				--input $< \
				--select "owl:deprecated='true'^^xsd:boolean" \
			extract \
				--method STAR \
				--term-file $(word 2, $^) \
			remove \
				--term-file $(word 2, $^) \
				--exclude-terms $(IMPORTDIR)/annotation_terms.txt \
				--select complement \
			$(call annotate-import,$@); fi

# ----------------------------------------
# Manually maintained mirrors and imports
# ----------------------------------------
# note: caro_import.owl is listed here, so it is NOT regenerated from mirror/caro.owl

MANUAL_MIRRORS = bfo2_classes ncbi caro cdt fma-jaws-teeth fma-lymph fma-mouth-mucosa fma-tmj fma-tongue
MANUAL_IMPORTS = bfo2_classes caro cdt ncbi fma-jaws-teeth fma-lymph fma-mouth-mucosa fma-tmj fma-tongue

$(patsubst %, mirror-%, $(MANUAL_MIRRORS)) \
$(patsubst %, $(MIRRORDIR)/%.owl, $(MANUAL_MIRRORS)) \
$(patsubst %, $(IMPORTDIR)/%_import.owl, $(MANUAL_IMPORTS)):
	if [ $(MIR) = true ]; then echo "$@ is manually maintained"; fi

# ----------------------------------------
# Mirroring upstream ontologies
# ----------------------------------------

# large ontologies whose mirror is stored gzipped ($(MIRRORDIR)/<name>.owl.gz)
GZIPPED_MIRRORS = chebi

# all mirrors downloaded from upstream: the ODK IMPORTS (excluding manually maintained mirrors),
# plus the imports built in this file that are not in IMPORTS
DOWNLOADED_MIRRORS = $(filter-out $(MANUAL_MIRRORS), $(IMPORTS)) mf ohmi pato uberon

ifeq ($(strip $(MIR)),true)

# mirror-% downloads the ontology and updates the mirror only if it has changed
# force-mirror-% updates the mirror regardless of whether the source has changed or not
mirror-% force-mirror-%: | $(TMPDIR) $(MIRRORDIR)
	$(call mirror-ontology,$*,,$(firstword $(subst -, ,$@)))

# gzipped mirrors: the gzipped ontology is downloaded and the mirror is stored gzipped
$(patsubst %, mirror-%, $(GZIPPED_MIRRORS)) \
$(patsubst %, force-mirror-%, $(GZIPPED_MIRRORS)): | $(TMPDIR) $(MIRRORDIR)
	$(call mirror-ontology,$(patsubst mirror-%,%,$(patsubst force-%,%,$@)),,$(firstword $(subst -, ,$@)),gz)

# $(MIRRORDIR)/%.owl is only built when the mirror file is missing, or when
# make is run with -B (e.g., the refresh-% and refresh-imports goals).
# The mirror directory is only updated if the download differs from the mirror.
.PRECIOUS: $(MIRRORDIR)/%.owl $(MIRRORDIR)/%.owl.gz
$(MIRRORDIR)/%.owl: | $(TMPDIR) $(MIRRORDIR)
	$(call mirror-ontology,$*,,)

$(MIRRORDIR)/%.owl.gz: | $(TMPDIR) $(MIRRORDIR)
	$(call mirror-ontology,$*,,,gz)

# mirror files, e.g. mirror/go.owl and mirror/chebi.owl.gz
DOWNLOADED_MIRROR_FILES = \
	$(patsubst %, $(MIRRORDIR)/%.owl, $(filter-out $(GZIPPED_MIRRORS), $(DOWNLOADED_MIRRORS))) \
	$(patsubst %, $(MIRRORDIR)/%.owl.gz, $(filter $(GZIPPED_MIRRORS), $(DOWNLOADED_MIRRORS)))

# all-mirrors only downloads mirrors that are missing
.PHONY: all-mirrors
all-mirrors:
	$(MAKE) $(DOWNLOADED_MIRROR_FILES)

# refresh-all-mirrors downloads every mirror, and updates the mirrors that have changed
.PHONY: refresh-all-mirrors
refresh-all-mirrors:
	$(MAKE) $(patsubst %, mirror-%, $(DOWNLOADED_MIRRORS))

# force-all-mirrors downloads every mirror, and updates all of them (even if unchanged)
.PHONY: force-all-mirrors
force-all-mirrors:
	$(MAKE) $(patsubst %, force-mirror-%, $(DOWNLOADED_MIRRORS))

else # MIR=false
$(MIRRORDIR)/%.owl $(MIRRORDIR)/%.owl.gz:
	@echo "Not refreshing $@ because the mirrorring pipeline is disabled (MIR=$(MIR))."
endif

# ----------------------------------------
# Refreshing imports
# ----------------------------------------
# These rebuild every import, whether or not its mirror was updated.
# (The ODK refresh-imports goals use the ODK IMPORTS list, which does not include mf, ohmi,
# pato and uberon.) obi is excluded until its import rule is fixed.

REFRESHED_IMPORTS = $(filter-out obi, $(DOWNLOADED_MIRRORS))

# refresh-all-imports updates the mirrors that have changed, then rebuilds all imports
.PHONY: refresh-all-imports
refresh-all-imports:
	$(MAKE) MIR=true IMP=true IMP_LARGE=true refresh-all-mirrors
	$(MAKE) no-mirror-refresh-all-imports

# no-mirror-refresh-all-imports rebuilds all imports from the current mirrors
# (MIR=false, so -B does not download the mirrors again)
.PHONY: no-mirror-refresh-all-imports
no-mirror-refresh-all-imports:
	$(MAKE) IMP=true IMP_LARGE=true MIR=false PAT=false \
		$(patsubst %, $(IMPORTDIR)/%_import.owl, $(REFRESHED_IMPORTS)) -B

# ----------------------------------------
# Helper functions
# ----------------------------------------

#### Import Functions ####

# common tail of every import pipeline: removes duplicate definitions if the rule has a
# *_remove_definitions.txt prerequisite (see below), adds rdfs:isDefinedBy, sets the
# ontology/version IRIs, and writes the import (OFN) via a temp file
# parameters: $(1): target
define annotate-import
			$(call remove-import-definitions,$(filter %_remove_definitions.txt,$^)) \
			annotate \
				--annotate-defined-by true \
				--ontology-iri $(URIBASE)/$(ONT)/$(1) \
				--version-iri $(URIBASE)/$(ONT)/imports/$(VERSION)/$(notdir $(1)) \
			convert --format ofn \
			--output $(1).tmp.owl && mv $(1).tmp.owl $(1)
endef

# Some terms get definitions from several imports. A term's definition should come from the
# ontology that owns its namespace (e.g., BFO terms from the BFO import), so the definitions
# (IAO:0000115) of the terms listed in $(IMPORTDIR)/<name>_remove_definitions.txt are removed
# from <name>_import.owl. To use it, add the file as a prerequisite of the import rule;
# imports without this prerequisite are not changed.
# parameters: $(1): remove definitions file (e.g., imports/ecto_remove_definitions.txt), may be empty
define remove-import-definitions
$(if $(strip $(1)),remove \
				--term-file $(strip $(1)) \
				--term IAO:0000115 \
				--axioms annotation \
				--signature true \
				--trim false \
				--preserve-structure false)
endef

# filters out all terms except those in the term file (and their ancestors)
# parameters: $(1): target; $(2): mirror file; $(3): term file;
#             $(4): optional extra ROBOT commands run after deprecated terms are removed
define filter-import
	if [ $(IMP) = true ]; then \
		$(ROBOT) \
			filter \
				--input $(2) \
				--term-file $(3) \
				--select "annotations self ancestors" \
				--axioms logical \
				--signature true \
				--trim true \
			remove \
				--select "owl:deprecated='true'^^xsd:boolean" \
			$(4) \
			$(call annotate-import,$(1)); fi
endef

# extracts a BOT module for the terms in the term file
# parameters: $(1): target; $(2): mirror file; $(3): term file
define bot-import
	if [ $(IMP) = true ]; then \
		$(ROBOT) \
			extract \
				--input $(2) \
				--term-file $(3) \
				--method BOT \
			remove \
				--select "owl:deprecated='true'^^xsd:boolean" \
			$(call annotate-import,$(1)); fi
endef

# extracts a MIREOT module using the term file as the lower terms
# parameters: $(1): target; $(2): mirror file; $(3): term file;
#             $(4): optional upper term;
#             $(5): optional extra selector applied when removing deprecated terms (e.g., classes)
define mireot-import
	if [ $(IMP) = true ]; then \
		$(ROBOT) \
			remove \
				--input $(2) \
				--select "owl:deprecated='true'^^xsd:boolean" \
				$(if $(strip $(5)),--select $(strip $(5))) \
			extract \
				--method MIREOT \
				$(if $(strip $(4)),--upper-term $(strip $(4))) \
				--lower-terms $(3) \
			$(call annotate-import,$(1)); fi
endef

# extracts a MIREOT branch, then a MIREOT module of the term file (minimal intermediates)
# parameters: $(1): target; $(2): mirror file; $(3): term file; $(4): branch-from term
define branch-mireot-import
	if [ $(IMP) = true ]; then \
		$(ROBOT) \
			remove \
				--input $(2) \
				--select "owl:deprecated='true'^^xsd:boolean" \
			extract \
				--method MIREOT \
				--branch-from-term $(4) \
			extract \
				--method MIREOT \
				--lower-terms $(3) \
				--intermediates minimal \
			$(call annotate-import,$(1)); fi
endef

#### Mirror Functions ####

# file extension of a mirror download: owl.gz if $(1) is "gz", otherwise owl
mirror-ext = $(if $(filter gz,$(strip $(1))),owl.gz,owl)

# General function for mirroring an ontology. The ontology is downloaded and
# converted with ROBOT (the conversion also checks the download is a valid ontology).
# The mirror is only updated if the converted download differs from the
# existing mirror, or if the update is forced.
# For large ontologies ($(4) = gz), the gzipped ontology (<name>.owl.gz) is downloaded and the
# mirror is stored gzipped. ROBOT reads .gz files but does not write them, so the converted
# file is compared with the unzipped mirror, and gzipped (with -n, so the output is
# reproducible) when the mirror is updated.
# parameters: $(1): name of the ontology to mirror;
#             $(2): optional base URL to download from (defaults to $(OBOBASE));
#             $(3): "force" to update regardless of whether the source has changed or not;
#             $(4): optional "gz" to download and store the mirror gzipped
define mirror-ontology
	@if [ "$(strip $(MIR))" = "true" ] && \
			[ "$(strip $(IMP))" = "true" ] && \
			[ "$(strip $(IMP_LARGE))" = "true" ]; then \
		echo "*** mirroring $(strip $(1)) ***"; \
		download_url_base=$(if $(strip $(2)),$(strip $(2)),$(OBOBASE)); \
		echo "url: $$download_url_base/$(strip $(1)).$(call mirror-ext,$(4))"; \
		curl -L $$download_url_base/$(strip $(1)).$(call mirror-ext,$(4)) \
			--create-dirs -o $(TMPDIR)/mirror-$(strip $(1)).temp.$(call mirror-ext,$(4)) --retry 4 --max-time 200 && \
		$(ROBOT) convert \
			--input $(TMPDIR)/mirror-$(strip $(1)).temp.$(call mirror-ext,$(4)) \
			--output $(TMPDIR)/mirror-$(strip $(1)).owl || exit 1; \
		rm -f $(TMPDIR)/mirror-$(strip $(1)).temp.$(call mirror-ext,$(4)); \
		if [ "$(strip $(4))" = "gz" ]; then \
			mirror_file=$(MIRRORDIR)/$(strip $(1)).owl.gz; \
			current_mirror="gzip -dc $$mirror_file"; \
			update_mirror="gzip -nc $(TMPDIR)/mirror-$(strip $(1)).owl"; \
		else \
			mirror_file=$(MIRRORDIR)/$(strip $(1)).owl; \
			current_mirror="cat $$mirror_file"; \
			update_mirror="cat $(TMPDIR)/mirror-$(strip $(1)).owl"; \
		fi; \
		if [ "$(strip $(3))" = "force" ] || \
				! ($$current_mirror 2>/dev/null | cmp -s - $(TMPDIR)/mirror-$(strip $(1)).owl) ; then \
			echo "Mirrors different or update is forced, !!! UPDATING !!!" && \
			$$update_mirror > $$mirror_file; \
		else \
			echo "Mirrors identical, !!! IGNORING !!!"; \
		fi; \
	fi
endef

#### Release Functions ####

# removes obsolete classes (and their descendants) and deprecated entities
# .json and .obo files are regenerated from the corresponding .owl file
# parameters: $(1): file to clean
define remove-obsolete-class
	src=$(1); fmt=owl; \
	case "$$src" in \
		*.json) src="$${src%.json}.owl"; fmt=json ;; \
		*.obo)  src="$${src%.obo}.owl";  fmt=obo ;; \
	esac; \
	echo "\n removing ObsoleteClass from $(1) (input: $$src) \n"; \
	$(ROBOT) \
		remove --input $$src \
			--select "owl:deprecated='true'^^xsd:boolean" \
		remove \
			--select "owl:deprecated='true'" \
		remove \
			--term oboInOwl:ObsoleteClass \
			--select "self descendants" \
		convert --format $$fmt --check false \
			--output $(TMPDIR)/$$(basename $(1)) && \
	mv $(TMPDIR)/$$(basename $(1)) $(1) || exit 1
endef

#### Testing Functions ####

# runs the reasoner over an ontology and discards the output
# parameters: $(1): input ontology; $(2): reasoner (e.g., HERMIT, ELK)
define reason-test
	$(ROBOT) reason --input $(1) --reasoner $(2) --equivalent-classes-allowed asserted-only \
		--exclude-tautologies structural --output test.owl && rm test.owl
endef

include ohd-subsets.Makefile
