/*
 * fw_app.c
 *
 * Copyright (C) 2022 Sylvain Munaut
 * SPDX-License-Identifier: MIT
 */

#include <alloca.h>
#include <stdint.h>
#include <stdbool.h>
#include <string.h>

#include "config.h"
#include "console.h"
#include "lcd.h"
#include "led.h"
#include "memtest.h"
#include "mini-printf.h"
#include "misc.h"
#include "msg.h"
#include "qpi.h"
#include "setpixel.h"
#include "mira.h"
#include "poly.h"

// ---------------------------------------------------------------------------
// Test routines
// ---------------------------------------------------------------------------

#define GR_CMD_LCD_INIT			0x00
#define GR_CMD_LCD_SETPIXEL		0x01
#define GR_CMD_LCD_BLIT			0x02
#define GR_CMD_LCD_MOVE_TO		0x03
#define GR_CMD_LCD_DRAW_TO		0x04
#define GR_CMD_LCD_RECT_TO		0x05
#define GR_CMD_LCD_SET_COLOR	0x06

static void
h_cmd_lcd_init_test(uint32_t param)
{
	int f;

	/* Check LCD is assigned to FPGA */
	gpio_set_dir(MISC_GPIO_LCD_MODE, false);
	if (!gpio_get_val(MISC_GPIO_LCD_MODE))
		return;

	/* Force LCD to reset */
	lcd_keep_reset();

	/* Check there is no fmark */
	f = measure_framerate();

	if (f != 0)
		return;

	/* Run init sequence */
	lcd_init();

	/* Fill LCD with pattern */
	lcd_fill(param);
}

static void
h_cmd_lcd_set_pixel(uint32_t param)
{
	int y = param >> 16;
	int x = param & 0xFFFF;
	//lcd_setpixel(x, y, 0xFFFF);
	set_pixel(y, x);
}

static void
h_cmd_lcd_blit(uint32_t param)
{
	wait_vsync();
	lcd_blit_from_psram(0);
}

static void
h_cmd_lcd_move_to(uint32_t param)
{
	int y = param >> 16;
	int x = param & 0xFFFF;
	move_to(y, x);
}

static void
h_cmd_lcd_draw_to(uint32_t param)
{
	int y = param >> 16;
	int x = param & 0xFFFF;
	draw_to(y, x);
}

static void
h_cmd_lcd_rect_to(uint32_t param)
{
	int y = param >> 16;
	int x = param & 0xFFFF;
	rect_to(y, x);
}

static void
h_cmd_lcd_set_color(uint32_t param)
{
	int color = param & 0xFFFF;
	set_color(color);
}

typedef void (*msg_handler_t)(uint32_t param);

const static struct {
	uint8_t cmd;
	msg_handler_t fn;
} handlers[] = {
	{ GR_CMD_LCD_INIT,			h_cmd_lcd_init_test },
	{ GR_CMD_LCD_SETPIXEL,		h_cmd_lcd_set_pixel },
	{ GR_CMD_LCD_BLIT,			h_cmd_lcd_blit },
	{ GR_CMD_LCD_MOVE_TO,		h_cmd_lcd_move_to },
	{ GR_CMD_LCD_DRAW_TO,		h_cmd_lcd_draw_to },
	{ GR_CMD_LCD_RECT_TO,		h_cmd_lcd_rect_to },
	{ GR_CMD_LCD_SET_COLOR,		h_cmd_lcd_set_color },
	{ 0, NULL }	/* guard */
};

static void
handle_message(void)
{
	/* Get message */
	uint32_t msg = msg_get_request();
	if (!(msg & 0x80000000))
	{
		msg_set_busy(true);   // Prevent gfx_idle from pulsing 1 while draining FIFO
		uint8_t  cmd = msg >> 24;
		uint32_t param = msg & 0xffffff;

		/* Find handler */
		for (int i=0; handlers[i].fn; i++)
		{
			if (handlers[i].cmd == cmd)
			{
				handlers[i].fn(param);
				msg_set_busy(false);  // Now both FIFO is empty AND blit/draw is 100% done!
				return;
			}
		}
		msg_set_busy(false);  // Now both FIFO is empty AND blit/draw is 100% done!
	}
}

// ---------------------------------------------------------------------------
// Main
// ---------------------------------------------------------------------------
void show_plasma(int t, int shift);

void main()
{
	uint32_t t = 0;
	int plasma = 0;
	int poly = 0;
	int sides = 3;
	int shift =  3;
	int angle = 0;
	int inc = 1;
	uint32_t before;
	uint32_t after;

	/* Init console IO */
	console_init();

	const uint8_t tx_buf[1] = { 0x35 };
	spi_xfer(tx_buf, 1, 0, NULL, 0);

	puts("MCH2022 iCE40 initialized\n");

	h_cmd_lcd_init_test(0);
	
	/* Main loop */
	while (1) {
		/* Poll for message */
		handle_message();     // Reads FIFO, draws or runs wait_vsync() + lcd_blit_from_psram(0)
		if (plasma) {
			// 1. Wacht op het begin van de verticale terugslag (V-Sync)
			wait_vsync();

			// 2. Start de hardware-blitter en wacht tot hij klaar is (~5,5 ms)
			lcd_blit_from_psram(0);

			// 3. De blitter is nu klaar (blit_active == 0) en de PSRAM is weer vrij.
			//    Gebruik de overige ~9 tot 11 ms om het volgende frame in PSRAM te tekenen!
			show_plasma(t++, shift);
		}
		if (poly) {
			// 1. Wacht op het begin van de verticale terugslag (V-Sync)
			wait_vsync();

			// 2. Start de hardware-blitter en wacht tot hij klaar is (~5,5 ms)
			lcd_blit_from_psram(0);

			// 3. De blitter is nu klaar (blit_active == 0) en de PSRAM is weer vrij.
			//    Gebruik de overige ~9 tot 11 ms om het volgende frame in PSRAM te tekenen!
			draw_polygon(sides, 100, angle += inc, 0xFFFF);
		}
		/* Debug interactive console */
		int cmd = getchar_nowait();
		switch (cmd) {
		case -1:
			break;

		case 'b':
			printf("Black LCD\n");
			lcd_fill(LCD_PATTERN_BLACK);
			window(W_LX, W_RX, W_TY, W_BY);
			mira(10000, M_X, M_Y, M_A, M_B);
			break;
		case 'l':
			h_cmd_lcd_init_test(0);
			break;
		case 'm':
			printf("Blit\n");
			lcd_blit_from_psram(0);
			break;
		case 'w':
			printf("write psram\n");
			lcd_cls();
			break;
		case 'r':
			printf("read psram: %08x\n", fb32[0]);
			for (int i = 0; i < 320*240/2; i++) {
				printf("%08x", fb32[i]);
			}
			break;
		case 'p':
			puts("psram_set_pixel\n");
			for (int i = 0; i < 320*240/2; i++)
				fb32[i] = 0xFFFFFFFF;
			for (int j = 0; j < 50; j++) {
				for (int i = 30; i < 200/2; i++) {
					fb32[i + 480 + j * 120] = 0xf800f800;
				}
			}
			psram_set_pixel(30, 60, 0xFFFF);
			//move_to(0, 0);
			//draw_to(239, 319);
			//draw_line(0, 0, 239, 319, 0xf800);
			for (int x = 100; x < 140; x++)
			{
				draw_line(40, x, 200, x, 0xf800);
			}
			set_color(0xf800);
			move_to(0, 0);
			draw_to(239, 319);
			//fill_rect(20, 30, 40, 50, 0x07E0);
			//set_color(0x07E0);
			set_color(0xf800);
			move_to(20, 30);
			rect_to(109, 179);
			break;
		case 'q':
			puts("lcd_set_pixel\n");
			lcd_fill(LCD_PATTERN_WHITE);
			lcd_setpixel(130, 200, 0xf800);
			break;
		case '1':
			plasma = !plasma;
			printf("plasma continuous %d\n", plasma);
			break;
		case '2':
			printf("plasma single step\n");
			wait_vsync();

			// 2. Start de hardware-blitter en wacht tot hij klaar is (~5,5 ms)
			lcd_blit_from_psram(0);

			// 3. De blitter is nu klaar (blit_active == 0) en de PSRAM is weer vrij.
			//    Gebruik de overige ~9 tot 11 ms om het volgende frame in PSRAM te tekenen!
			before = cycles_now();
			show_plasma(t++, shift);
			after = cycles_now();
			printf("cycles elapsed: %d\n", after - before);
			break;
		case '3':
			if (++shift > 3)
				shift = 0;;
			printf("plasma shift %d\n", shift);
			break;
		case '4':
			printf("poly single step\n");
			wait_vsync();
			before = cycles_now();
			lcd_blit_from_psram(0);
			after = cycles_now();
			printf("cycles elapsed for blit: %d\n", after - before);
			draw_polygon(sides, 100, angle += inc, 0xF800);
			after = cycles_now();
			printf("cycles elapsed total : %d\n", after - before);
			break;
		case '5':
			poly = !poly;
			if (!poly) sides = 3;
			printf("poly continuous %d\n", poly);
			break;
		case '6':
			sides++;
			printf("poly sides %d\n", sides);
			break;
		case '7':
			if (++inc == 8) inc = 0;
			printf("speed %d\n", inc);
			break;
		}
	}
}
