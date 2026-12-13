# CSPP build-profile resolution for the root Makefile.

BUILD_OPTIONS_SIGNATURE_FILE ?= .cspp-build-options

BUILD_OPTION_NAMES := o d cl i cp0 fc xf xl p xp bp xbp c loadspd dumpspd \
                      loadbpd dumpbpd compile pdhtml gac gic pps psi wpo
_PROFILE_SIGNATURE_NAMES := VARIANT $(BUILD_OPTION_NAMES)
BUILD_SIGNATURE_NAMES := CSPP_BUILD_SCRIPT_SIGNATURE $(_PROFILE_SIGNATURE_NAMES)

# Quote values before passing user-supplied flags through a shell.
build-shell-quote = '$(subst ','"'"',$(1))'

VARIANT ?= release
ifeq ($(filter $(VARIANT),release debug coverage),)
$(error VARIANT must be release, debug, or coverage)
endif

_variant_o := 3
_variant_d := 0
_variant_cl :=
_variant_i := t
_variant_cp0 :=
_variant_fc :=
_variant_xf :=
_variant_xl :=
_variant_p :=
_variant_xp :=
_variant_bp :=
_variant_xbp :=
_variant_c := f
_variant_loadspd :=
_variant_dumpspd :=
_variant_loadbpd :=
_variant_dumpbpd :=
_variant_compile := compile-file
_variant_pdhtml :=
_variant_gac :=
_variant_gic :=
_variant_pps :=
_variant_psi := t
_variant_wpo := t

ifeq ($(VARIANT),debug)
_variant_o := 0
_variant_d := 3
endif
ifeq ($(VARIANT),coverage)
_variant_o := 0
_variant_c := t
_variant_psi := t
_variant_p := t
endif

# Command-line and environment values remain authoritative over profile defaults.
$(foreach option,$(BUILD_OPTION_NAMES),$(eval $(option) ?= $(_variant_$(option))))
BUILD_TEST_COVERAGE := f
BUILD_TEST_OPTIMIZE_LEVEL ?= $(if $(filter 0,$(o)),0,2)
BUILD_OPTIONS_SIGNATURE = $(foreach option,$(BUILD_SIGNATURE_NAMES),$(option)=$($(option)))

_release_signature := VARIANT=release o=3 d=0 cl= i=t cp0= fc= xf= xl= \
  p= xp= bp= xbp= c=f loadspd= dumpspd= loadbpd= dumpbpd= compile=compile-file \
  pdhtml= gac= gic= pps= psi=t wpo=t
_debug_signature := VARIANT=debug o=0 d=3 cl= i=t cp0= fc= xf= xl= \
  p= xp= bp= xbp= c=f loadspd= dumpspd= loadbpd= dumpbpd= compile=compile-file \
  pdhtml= gac= gic= pps= psi=t wpo=t
_coverage_signature := VARIANT=coverage o=0 d=0 cl= i=t cp0= fc= xf= xl= \
  p=t xp= bp= xbp= c=t loadspd= dumpspd= loadbpd= dumpbpd= compile=compile-file \
  pdhtml= gac= gic= pps= psi=t wpo=t

_PROFILE_SIGNATURE := $(foreach option,$(_PROFILE_SIGNATURE_NAMES),$(option)=$($(option)))
BUILD_VARIANT_LABEL :=
ifeq ($(_PROFILE_SIGNATURE),$(_release_signature))
BUILD_VARIANT_LABEL := release
endif
ifeq ($(_PROFILE_SIGNATURE),$(_debug_signature))
BUILD_VARIANT_LABEL := debug
endif
ifeq ($(_PROFILE_SIGNATURE),$(_coverage_signature))
BUILD_VARIANT_LABEL := coverage
endif

define print-build-options
	@printf '\033[1;36mCSPP build options\033[0m'; \
	if [ -n '$(BUILD_VARIANT_LABEL)' ]; then printf ' (variant=%s)' '$(BUILD_VARIANT_LABEL)'; fi; \
	printf '\n'; \
	printf '\033[2m%s\033[0m\n' $(call build-shell-quote,$(BUILD_OPTIONS_SIGNATURE)); \
	printf '\033[1;36mOptional libraries\033[0m\n'; \
	printf '  %-16s %-34s %-18s %s\n' Library Requirement pkg-config Status; \
	$(foreach name,$(OPTIONAL_DEPENDENCY_NAMES),\
	  printf '  %-16s %-34s %-18s %s\n' '$(or $(OPTIONAL_DEPENDENCY_LABEL_$(name)),$(name))' '$(OPTIONAL_DEPENDENCY_VERSION_REQ_$(name))' '$(or $(RESOLVED_PACKAGE_VERSION_$(name)),not reported)' '$(if $(filter 1,$(RESOLVED_WITH_$(name))),enabled$(if $(filter auto,$(WITH_$(name))), (auto),(required)),$(if $(filter 0,$(WITH_$(name))),disabled,unavailable (auto)))'; \
	)
endef

# Pass resolved settings as data; compiler behavior lives in tools/.
BUILD_SCRIPT_ARGUMENTS = $(foreach option,$(BUILD_OPTION_NAMES),\
  $(call build-shell-quote,$(option)=$(strip $($(option)))))
