#include <stdbool.h>
#include <stdint.h>

#include "config.h"

volatile uint32_t *fb32 = (volatile uint32_t *)PSRAM_BASE;
static uint16_t fg_color = 0xFFFF;

void lcd_cls(void)
{
	for (int i = 0; i < 320*240/2; i++)
		fb32[i] = 0x00000000;
}

void psram_set_pixel(int x, int y, uint16_t color)
{
    uint32_t pix_idx = (uint32_t)(y * 240 + x);
    uint32_t word_idx = pix_idx >> 1;
    uint32_t word = fb32[word_idx];

    if (pix_idx & 1)
        word = (word & 0xFFFF0000) | color;           // Lage 16 bits (oneven pixel)
    else
        word = (word & 0x0000FFFF) | ((uint32_t)color << 16); // Hoge 16 bits (even pixel)

    fb32[word_idx] = word;
}

void set_pixel(int x, int y)
{
    uint32_t pix_idx = (uint32_t)(y * 240 + x);
    uint32_t word_idx = pix_idx >> 1;
    uint32_t word = fb32[word_idx];

    if (pix_idx & 1)
        word = (word & 0xFFFF0000) | fg_color;           // Lage 16 bits (oneven pixel)
    else
        word = (word & 0x0000FFFF) | ((uint32_t)fg_color << 16); // Hoge 16 bits (even pixel)

    fb32[word_idx] = word;
}

struct wb_gfx_accel {
    uint32_t src_addr; // 0x3FFEC: PSRAM word address for sprites
    uint32_t csr;      // 0x3FFF0: Bit 31=busy, Write 1=line, 2=rect, 3=sprite
    uint32_t p0;       // 0x3FFF4: (y0 << 16) | (x0 & 0xFFFF)
    uint32_t p1;       // 0x3FFF8: (y1 << 16) | (x1 & 0xFFFF)
    uint32_t color;    // 0x3FFFC: 16-bit RGB565 color
} __attribute__((packed, aligned(4)));

static volatile struct wb_gfx_accel * const gfx_regs = (void *)(PSRAM_BASE + 0x3FFEC);

void draw_line(int x0, int y0, int x1, int y1, uint16_t color)
{
    while (gfx_regs->csr & (1 << 31));
    gfx_regs->p0    = ((uint32_t)(uint16_t)y0 << 16) | (uint16_t)x0;
    gfx_regs->p1    = ((uint32_t)(uint16_t)y1 << 16) | (uint16_t)x1;
    gfx_regs->color = color;
    gfx_regs->csr   = 1;
    while (gfx_regs->csr & (1 << 31));
}

void move_to(int x, int y)
{
    while (gfx_regs->csr & (1 << 31));
    gfx_regs->p0    = ((uint32_t)(uint16_t)y << 16) | (uint16_t)x;
}

void draw_to(int x, int y)
{
    while (gfx_regs->csr & (1 << 31));
    gfx_regs->p1    = ((uint32_t)(uint16_t)y << 16) | (uint16_t)x;
    gfx_regs->color = fg_color;
    gfx_regs->csr   = 1;
    while (gfx_regs->csr & (1 << 31));
}

void fill_rect(int x, int y, int w, int h, uint16_t color)
{
    if (w <= 0 || h <= 0) return;
    while (gfx_regs->csr & (1 << 31));
    gfx_regs->p0    = ((uint32_t)(uint16_t)y << 16) | (uint16_t)x;
    gfx_regs->p1    = ((uint32_t)(uint16_t)(y + h - 1) << 16) | (uint16_t)(x + w - 1);
    gfx_regs->color = color;
    gfx_regs->csr   = 2;
    while (gfx_regs->csr & (1 << 31));
}

void rect_to(int x, int y)
{
    while (gfx_regs->csr & (1 << 31));
    gfx_regs->p1    = ((uint32_t)(uint16_t)y << 16) | (uint16_t)x;
    gfx_regs->color = fg_color;
    gfx_regs->csr   = 2;
    while (gfx_regs->csr & (1 << 31));
}

void set_color(uint16_t color)
{
    fg_color = color;
}
