# Project config
PROJ := spi_skeleton

PROJ_DEPS := spi_slave no2ice40 no2misc
PROJ_RTL_SRCS := $(addprefix rtl/, \
	sysmgr.v \
	t65.v \
	cpu6510.v \
	c64_pla.v \
	c64_mem.v \
	cia6526.v \
	vic6569.v \
	sid_uart_streamer.v \
	c64_lcd.v \
	c64_soc.v \
)

PROJ_TOP_SRC := rtl/top.v
PROJ_TOP_MOD := top

# Toolchain config
NEXTPNR_SEED ?= 15
NEXTPNR_ARGS = --no-promote-globals --seed $(NEXTPNR_SEED)

# Include default rules
include ../_common/build.mk
