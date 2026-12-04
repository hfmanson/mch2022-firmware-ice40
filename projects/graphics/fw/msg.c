/*
 * msg.c
 *
 * Driver for the messaging system over SPI between
 * PicoRV and the ESP32
 *
 * Copyright (C) 2022 Sylvain Munaut
 * SPDX-License-Identifier: MIT
 */

#include <stdbool.h>
#include <stdint.h>

#include "config.h"
#include "msg.h"


struct wb_msg {
	uint32_t csr;
	uint32_t data;
} __attribute__((packed,aligned(4)));

#define MSG_CSR_REQ_PENDING		(1 << 0)
#define MSG_CSR_BUSY_SET		(1 << 1)
#define MSG_CSR_RESP_START		(1 << 2)
#define MSG_CSR_RESP_STOP		(1 << 3)
#define MSG_CSR_BUSY_CLEAR		(1 << 4)

#define MSG_DATA_INVALID		(1 << 31)


static volatile struct wb_msg * const msg_regs = (void*)(MSG_BASE);


bool
msg_pending(void)
{
	return !!(msg_regs->csr & MSG_CSR_REQ_PENDING);
}

void
msg_set_busy(bool busy) {
    msg_regs->csr = busy ? MSG_CSR_BUSY_SET : MSG_CSR_BUSY_CLEAR;
}

uint32_t
msg_get_request(void)
{
	uint32_t msg = 0x80000000;
	uint32_t r = msg_regs->data;	
	if (!(r & MSG_DATA_INVALID)) {
		/* Read remaining 3 bytes of this 4-byte command */
		msg = r & 0xff;
		for (int i = 0; i < 3; i++) {
			while ((r = msg_regs->data) & MSG_DATA_INVALID)
				;
			msg = (msg << 8) | (r & 0xff);
		}
	}
	return msg;
}

void
msg_put_response(uint32_t v)
{
	msg_regs->csr = MSG_CSR_RESP_START;
	msg_regs->data = (v >> 24) & 0xff;
	msg_regs->data = (v >> 16) & 0xff;
	msg_regs->data = (v >>  8) & 0xff;
	msg_regs->data = (v      ) & 0xff;
	msg_regs->csr = MSG_CSR_RESP_STOP;
}
