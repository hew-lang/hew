# Keep version metadata current without watching the entire checkout in Cargo.
export HEW_BUILD_SOURCE_ROOT := $(CURDIR)
HEW_BUILD_TRACK_DIRTY ?= 1
ifeq ($(HEW_BUILD_TRACK_DIRTY),1)
export HEW_BUILD_GIT_DIRTY := $(if $(shell git status --porcelain --untracked-files=no 2>/dev/null),dirty,clean)
endif
