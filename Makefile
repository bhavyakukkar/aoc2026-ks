BUILD ?= build

DAY ?= 01
INPUT ?= sample
PART ?= 1

run: ${BUILD}/day${DAY}
	cd day${DAY} && \
	INPUT=${INPUT} PART=${PART} ../${BUILD}/day${DAY}
build: ${BUILD}/day${DAY}
	@echo built

${BUILD}/day${DAY}.c: day${DAY}/main.ks common.ks
	cd day${DAY} && \
	kast compile --target c --output ../$@ main.ks
${BUILD}/day${DAY}: ${BUILD}/day${DAY}.c
	gcc ${CFLAGS} -I${KAST_LIB}/c-runtime/include -lm -o $@ $< ${KAST_LIB}/c-runtime/src/*

