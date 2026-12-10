# Heap space for QVM in MiB.
QVM_WORKSPACE ?= 4096
THIS_DIR:=$(dir $(realpath $(lastword $(MAKEFILE_LIST))))
UNAME_S:=$(shell uname -s)
# The probe loads ASDF itself, since an SBCL without init files
# doesn't have it. The clean targets below refuse to run if this comes
# back empty, since QVM_LISP_CACHE would then be this directory.
LISP_CACHE ?= $(shell $(SBCL_BIN) --noinform --non-interactive --no-userinit --no-sysinit --eval '(require :asdf)' --eval '(princ asdf:*user-cache*)' 2>/dev/null)
QVM_LISP_CACHE ?= $(LISP_CACHE)$(THIS_DIR)

# QVM feature flags (in QVM_FEATURES)
QVM_FEATURE_FLAGS=$(foreach feature,$(QVM_FEATURES),--eval '(pushnew :$(feature) *features*)')

COMMIT_HASH=$(shell git rev-parse --short HEAD)
RIGETTI_LISP_LIBRARY_HOME=../

SBCL_BIN=sbcl
SBCL=$(SBCL_BIN) --dynamic-space-size $(QVM_WORKSPACE) --noinform --non-interactive --no-userinit --no-sysinit

QUICKLISP_HOME ?= $(HOME)/quicklisp
QUICKLISP_SETUP=$(QUICKLISP_HOME)/setup.lisp
QUICKLISP=$(SBCL) --load $(QUICKLISP_HOME)/setup.lisp \
	--eval '(push (truename ".") asdf:*central-registry*)' \
	--eval '(push :hunchentoot-no-ssl *features*)' \
	--eval "(push (truename \"$(RIGETTI_LISP_LIBRARY_HOME)\") ql:*local-project-directories*)" \
	$(QVM_FEATURE_FLAGS)

QUICKLISP_BOOTSTRAP_URL=https://beta.quicklisp.org/quicklisp.lisp

PREFIX ?= /usr/local

all: qvm

###############################################################################
# SETUP
###############################################################################

$(QUICKLISP_SETUP):
	mkdir -p $(QUICKLISP_HOME)
	curl -o $(QUICKLISP_HOME)/quicklisp-bootstrap.lisp \
		$(QUICKLISP_BOOTSTRAP_URL)
	$(SBCL) --load $(QUICKLISP_HOME)/quicklisp-bootstrap \
		--eval "(quicklisp-quickstart:install :path \"$(QUICKLISP_HOME)\")"

system-index.txt: $(QUICKLISP_SETUP)
	$(QUICKLISP) \
		$(FOREST_SDK_FEATURE) \
		--eval '(ql:quickload "cffi-grovel")' \
		--eval '(ql:quickload "qvm-app")' \
		--eval '(ql:write-asdf-manifest-file "system-index.txt")'

###############################################################################
# DEPENDENCIES
###############################################################################

install-test-deps:
ifeq ($(UNAME_S),Linux)
ifeq ($(shell sed -n "s/^ID=//p" /etc/os-release),debian)
	apt-get update && apt-get install -y git libblas-dev libffi-dev liblapack-dev libzmq3-dev
else ifeq ($(shell sed -n "s/^ID=//p" /etc/os-release),ubuntu)
	apt-get update && apt-get install -y git libblas-dev libffi-dev liblapack-dev libzmq3-dev
else
	@echo "Only Debian and Ubuntu are supported by this target." >&2; exit 1
endif
else
	@echo "Only Linux is supported by this target." >&2; exit 1
endif

dump-version-info:
	$(QUICKLISP) \
		--eval '(format t "~A ~A" (lisp-implementation-type) (lisp-implementation-version))' \
		--eval '(print (ql-dist:find-system "magicl"))' \
		--eval '(print (ql-dist:find-system "rpcq"))' \
		--eval '(print (ql-dist:find-system "quilc"))' \
		--eval '(terpri)' --quit

###############################################################################
# BUILD
###############################################################################

# FOREST_SDK_OPTION *must* come last - it triggers the end of normal
# SBCL option processing
qvm: system-index.txt
	$(SBCL) $(FOREST_SDK_FEATURE) \
	        --eval "(setf sb-ext:\*on-package-variance\* '(:warn (:swank :swank-backend :swank-repl) :error t))" \
		--eval '(push :hunchentoot-no-ssl *features*)' \
		$(QVM_FEATURE_FLAGS) \
		--load build-app.lisp \
                $(FOREST_SDK_OPTION)

qvm-sdk-base: FOREST_SDK_FEATURE=--eval '(pushnew :forest-sdk *features*)' \
	--eval '(push :drakma-no-ssl *features*)'
qvm-sdk-base: QVM_WORKSPACE=10240
qvm-sdk-base: clean clean-cache qvm

# By default, relocate shared libraries on SDK builds
qvm-sdk: FOREST_SDK_OPTION=--qvm-sdk
qvm-sdk: qvm-sdk-base

# Don't relocate shared libraries on barebones SDK builds
qvm-sdk-barebones: qvm-sdk-base

DOCKER_BUILD_TARGET=all
DOCKER_TAG=rigetti/qvm:$(COMMIT_HASH)
.PHONY: docker
docker: Dockerfile
	docker build --build-arg build_target=$(DOCKER_BUILD_TARGET) \
		-t $(DOCKER_TAG) .

docker-sdk: DOCKER_BUILD_TARGET=qvm-sdk
docker-sdk: DOCKER_TAG=qvm-sdk
docker-sdk: docker

docker-sdk-barebones: DOCKER_BUILD_TARGET=qvm-sdk-barebones
docker-sdk-barebones: DOCKER_TAG=qvm-sdk-barebones
docker-sdk-barebones: docker

###############################################################################
# INSTALL/UNINSTALL
###############################################################################

 .PHONY: install
install: qvm
	install -d $(DESTDIR)$(PREFIX)/bin/
	install qvm $(DESTDIR)$(PREFIX)/bin/

 .PHONY: uninstall
uninstall:
	rm -f $(DESTDIR)$(PREFIX)/bin/qvm

###############################################################################
# TEST
###############################################################################

# The test targets use the headless runners, which run every test and
# exit with a nonzero status if any test fails.

# Run the tests with full safety. This uses its own compilation cache,
# because ASDF doesn't recompile when only the policy changes.
QVM_TESTSAFE_CACHE ?= /tmp/qvm-testsafe-cache
testsafe: $(QUICKLISP_SETUP)
	XDG_CACHE_HOME="$(QVM_TESTSAFE_CACHE)" $(QUICKLISP) \
		 --eval "(sb-ext:restrict-compiler-policy 'safety 3)" \
		 --eval "(sb-ext:restrict-compiler-policy 'debug 3)" \
		 --eval '(ql:quickload :qvm-tests)' \
		 --eval '(qvm-tests:run-qvm-tests :headless t)'

test: test-lib test-app

test-lib: QVM_FEATURES=qvm-intrinsics
test-lib: $(QUICKLISP_SETUP)
	$(QUICKLISP) \
		 --eval '(ql:quickload :qvm-tests)' \
		 --eval '(qvm-tests:run-qvm-tests :headless t)'

test-app: QVM_FEATURES=qvm-intrinsics
test-app: $(QUICKLISP_SETUP)
	$(QUICKLISP) \
		 --eval '(ql:quickload :qvm-app-tests)' \
		 --eval '(qvm-app-tests:run-qvm-app-tests :headless t)'

test-ccl:
	ccl --batch --eval '(ql:quickload :qvm)' --eval '(quit)'

coverage: QVM_FEATURES=qvm-intrinsics
coverage:
	$(QUICKLISP) --load coverage-report/coverage-report.lisp

###############################################################################
# CLEAN
###############################################################################

# Clean the executables
clean:
	rm -f qvm build-output.log system-index.txt

# Clean the Lisp cache, reindex local projects.
clean-cache:
	$(if $(strip $(LISP_CACHE)),,$(error Could not determine the Lisp cache directory))
	@echo "Deleting $(LISP_CACHE)"
	$(QUICKLISP) \
             --eval "(ql:register-local-projects)"
	rm -rf "$(LISP_CACHE)"

clean-qvm-cache:
	$(if $(strip $(LISP_CACHE)),,$(error Could not determine the Lisp cache directory))
	@echo "Deleting $(QVM_LISP_CACHE)"
	$(QUICKLISP) \
		--eval "(ql:register-local-projects)"
	rm -rf "$(QVM_LISP_CACHE)"

clean-quicklisp:
	@echo "Cleaning up old projects in Quicklisp"
	$(QUICKLISP) \
             --eval '(ql-dist:clean (ql-dist:dist "quicklisp"))'

cleanall: clean clean-cache clean-quicklisp
	@echo "All cleaned and reindexed."

###############################################################################
# QUICKLISP UTILITES
###############################################################################

# Download and install Quicklisp, and make it load at SBCL startup.
# The init file is only extended with lines it doesn't already have.
SBCLRC_LOAD_QUICKLISP='\#-quicklisp(let ((i(merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))(when(probe-file i)(load i)))'
SBCLRC_LOCAL_PROJECTS='\#+quicklisp(push "$(dir $(patsubst %/,%,$(THIS_DIR)))" ql:*local-project-directories*)'
quicklisp:
	test -f $(HOME)/quicklisp/setup.lisp || { \
	  curl -fsSL -o /tmp/quicklisp.lisp "$(QUICKLISP_BOOTSTRAP_URL)" && \
	  sbcl --noinform --non-interactive \
	       --load /tmp/quicklisp.lisp \
	       --eval '(quicklisp-quickstart:install)' && \
	  rm -f /tmp/quicklisp.lisp; }
	grep -qsF $(SBCLRC_LOAD_QUICKLISP) ~/.sbclrc || echo $(SBCLRC_LOAD_QUICKLISP) >> ~/.sbclrc
	grep -qsF $(SBCLRC_LOCAL_PROJECTS) ~/.sbclrc || echo $(SBCLRC_LOCAL_PROJECTS) >> ~/.sbclrc

# Update Quicklisp.
deps: $(QUICKLISP_SETUP)
	rm -f system-index.txt
	$(QUICKLISP) --eval '(ql:update-client :prompt nil)'
	$(QUICKLISP) --eval '(ql:update-dist "quicklisp" :prompt nil)'
