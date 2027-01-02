`default_nettype none

module c64_lcd (
    input  wire        clk,
    input  wire        rst,
    // CPU & Wishbone snoop inputs
    input  wire [15:0] cpu_ab,
    input  wire [7:0]  cpu_do,
    input  wire        cpu_we_ram,
    input  wire        col_we,
    input  wire        chr_we,
    input  wire [10:0] chr_waddr,
    input  wire [15:0] chr_wdata,
    // VIC-II & CIA2 registers
    input  wire [3:0]  border_col,
    input  wire [3:0]  bg0_col,
    input  wire [3:0]  bg1_col,
    input  wire [3:0]  bg2_col,
    input  wire [3:0]  bg3_col,
    input  wire [7:0]  d018,
    input  wire        bmm,
    input  wire        ecm,
    input  wire        mcm,
    input  wire [1:0]  cia2_bank_n,
    output reg  [3:0]  col_rdata,
    // RAM
    input  wire        wb_ram_we,
    input  wire        wb_half,
    input  wire [15:0] wb_addr,
    input  wire [31:0] wb_wdata,    
    // MCH2022 parallel LCD pins
    output reg  [7:0]  lcd_d,
    output reg         lcd_rs,
    output wire        lcd_wr_n,
    output wire        lcd_cs_n,
    output reg         lcd_rst_n,
    input  wire        lcd_fmark
);

    assign lcd_cs_n = 1'b0;

    reg wr_pulse;
    SB_IO #(
        .PIN_TYPE(6'b0100_01)
    ) io_wr (
        .OUTPUT_CLK    (clk),
        .PACKAGE_PIN   (lcd_wr_n),
        .D_OUT_0       (1'b0),
        .D_OUT_1       (wr_pulse),
        .OUTPUT_ENABLE (1'b1)
    );

    // VIC-II 16 KB bank & $D018 screen/charset/bitmap decoding
    wire [1:0]  vic_bank     = ~cia2_bank_n;
    wire [15:0] scr_base     = {vic_bank, d018[7:4], 10'd0};
    wire        use_char_rom = (!bmm) && (!vic_bank[0]) && (d018[3:2] == 2'b01);

    // CPU snoop for Screen RAM ($0400) and RAM Charsets ($0800-$0FFF, $3000-$3FFF)
    wire        scr_hit       = cpu_we_ram && ((cpu_ab & 16'hFC00) == scr_base);
    wire        cpu_chr_hit   = cpu_we_ram && (cpu_ab[15:14] == vic_bank) &&
                                (bmm ? (cpu_ab[13] == d018[3]) : (cpu_ab[13] || cpu_ab[11]));
    wire [12:0] cpu_chr_waddr = bmm ? cpu_ab[12:0] : {cpu_ab[13], cpu_ab[11:0]};

    // Filtered Wishbone snoop: ONLY C64 RAM $0800-$0FFF and $3000-$3FFF (never $4000+!)
    wire [14:0] wb_c64_waddr  = {wb_addr[13:0], wb_half}; // 16-bit halfword address in 64 KB
    wire        wb_in_bank0   = wb_ram_we && (wb_addr[15:14] == 2'b10) && (wb_c64_waddr[14:13] == 2'b00);
    wire        wb_chr_hit    = wb_in_bank0 && (wb_c64_waddr[12] || wb_c64_waddr[10]);
    wire [11:0] wb_chr_waddr  = {wb_c64_waddr[12], wb_c64_waddr[10:0]};
    wire [15:0] wb_chr_wdata  = wb_half ? wb_wdata[31:16] : wb_wdata[15:0];

    reg [7:0]  scr_buf     [0:1023];
    reg [3:0]  col_buf     [0:1023];
    reg [15:0] chr_buf     [0:2047];
    reg [7:0]  ram_chr_lo  [0:4095]; // Even bytes of $0800-$0FFF & $3000-$3FFF
    reg [7:0]  ram_chr_hi  [0:4095]; // Odd bytes of $0800-$0FFF & $3000-$3FFF

    always @(posedge clk) begin
        if (scr_hit)    scr_buf[cpu_ab[9:0]] <= cpu_do;
        if (col_we)     col_buf[cpu_ab[9:0]] <= cpu_do[3:0];
        if (chr_we)     chr_buf[chr_waddr]   <= chr_wdata;

        if (wb_chr_hit) begin
            ram_chr_lo[wb_chr_waddr] <= wb_chr_wdata[7:0];
            ram_chr_hi[wb_chr_waddr] <= wb_chr_wdata[15:8];
        end else if (cpu_chr_hit) begin
            if (!cpu_chr_waddr[0]) ram_chr_lo[cpu_chr_waddr[12:1]] <= cpu_do;
            else                   ram_chr_hi[cpu_chr_waddr[12:1]] <= cpu_do;
        end

        col_rdata <= col_buf[cpu_ab[9:0]];
    end

    function [15:0] pal565(input [3:0] idx);
        case (idx)
            4'h0: pal565 = 16'h0000; // 0: Black        (  0,   0,   0)
            4'h1: pal565 = 16'hFFFF; // 1: White        (255, 255, 255)
            4'h2: pal565 = 16'h69A5; // 2: Red          (104,  55,  43)
            4'h3: pal565 = 16'h7576; // 3: Cyan         (112, 164, 178)
            4'h4: pal565 = 16'h69F0; // 4: Purple       (111,  61, 134)
            4'h5: pal565 = 16'h5C68; // 5: Green        ( 88, 141,  67)
            4'h6: pal565 = 16'h314F; // 6: Blue         ( 53,  40, 121)
            4'h7: pal565 = 16'hBE6D; // 7: Yellow       (184, 199, 111)
            4'h8: pal565 = 16'h6A64; // 8: Orange       (111,  79,  37)
            4'h9: pal565 = 16'h41C0; // 9: Brown        ( 67,  57,   0)
            4'hA: pal565 = 16'h9B4B; // A: Light Red    (154, 103,  89)
            4'hB: pal565 = 16'h4228; // B: Dark Grey    ( 68,  68,  68)
            4'hC: pal565 = 16'h6B6D; // C: Medium Grey  (108, 108, 108)
            4'hD: pal565 = 16'h9EB0; // D: Light Green  (154, 210, 132)
            4'hE: pal565 = 16'h6AF6; // E: Light Blue   (108,  94, 181)
            4'hF: pal565 = 16'h94B2; // F: Light Grey   (149, 149, 149)
        endcase
    endfunction

    // Synchronize VSYNC (lcd_fmark)
    reg [2:0] vsync_sr;
    always @(posedge clk) begin
        if (rst) vsync_sr <= 3'b000;
        else     vsync_sr <= {vsync_sr[1:0], lcd_fmark};
    end
    wire vsync_rise = (vsync_sr[2:1] == 2'b01);

    reg [8:0]  px;
    reg [7:0]  py;
    reg [15:0] latched_rgb;

    wire       in_border = (py < 8'd20) || (py >= 8'd220);
    wire [7:0] cy        = py - 8'd20;
    wire [9:0] cell_addr = {cy[7:3], 5'd0} + {2'd0, cy[7:3], 3'd0} + {4'd0, px[8:3]};

    // Stage 1: synchronous read from Screen RAM & Color RAM mirrors
    reg [7:0] scr_code;
    reg [3:0] fg_idx;
    reg [2:0] px_s1;
    reg       border_s1;
    always @(posedge clk) begin
        scr_code  <= scr_buf[cell_addr];
        fg_idx    <= col_buf[cell_addr];
        px_s1     <= px[2:0];
        border_s1 <= in_border;
    end

    // Stage 2: synchronous read from Char ROM and Bitmap/RAM-Charset mirrors
    wire [7:0]  eff_code = ecm ? {2'b00, scr_code[5:0]} : scr_code;
    wire [12:0] gfx_addr = bmm ? {cell_addr, cy[2:0]} : {d018[3], d018[1], eff_code, cy[2:0]};

    reg [15:0] rom_glyph_word;
    reg [7:0]  ram_glyph_lo, ram_glyph_hi;
    reg        gfx_odd;
    reg [3:0]  fg_dly;
    reg [7:0]  scr_dly;
    reg [2:0] px_s2;
    reg       border_s2;
    always @(posedge clk) begin
        rom_glyph_word <= chr_buf[{d018[1], eff_code, cy[2:1]}];
        ram_glyph_lo   <= ram_chr_lo[gfx_addr[12:1]];
        ram_glyph_hi   <= ram_chr_hi[gfx_addr[12:1]];
        gfx_odd        <= gfx_addr[0];
        fg_dly         <= fg_idx;
        scr_dly        <= scr_code;
        px_s2          <= px_s1;
        border_s2      <= border_s1;
    end

    wire [7:0] ram_glyph_byte = gfx_odd ? ram_glyph_hi : ram_glyph_lo;
    wire [7:0] rom_glyph_bits = cy[0] ? rom_glyph_word[15:8] : rom_glyph_word[7:0];
    wire [7:0] glyph_bits     = use_char_rom ? rom_glyph_bits : ram_glyph_byte;

    // 5-mode C64 color decoder (Standard Text, Multicolor Text, ECM, Hi-Res Bitmap, Multicolor Bitmap)
    wire       pix_bit  = glyph_bits[3'd7 - px_s2];
    wire [1:0] mc_pair  = glyph_bits[{3'd3 - px_s2[2:1], 1'b0} +: 2];

    wire [3:0] mc_col  = (mc_pair == 2'b00) ? bg0_col :
                         (mc_pair == 2'b01) ? (bmm ? scr_dly[7:4] : bg1_col) :
                         (mc_pair == 2'b10) ? (bmm ? scr_dly[3:0] : bg2_col) :
                                              (bmm ? fg_dly       : {1'b0, fg_dly[2:0]});

    wire [3:0] ecm_bg  = (scr_dly[7:6] == 2'b00) ? bg0_col :
                         (scr_dly[7:6] == 2'b01) ? bg1_col :
                         (scr_dly[7:6] == 2'b10) ? bg2_col : bg3_col;

    wire       use_mc  = mcm && (bmm || ecm || fg_dly[3]);
    wire [3:0] text_c  = pix_bit ? (mcm ? {1'b0, fg_dly[2:0]} : fg_dly) : (ecm ? ecm_bg : bg0_col);
    wire [3:0] act_col = use_mc  ? mc_col : (bmm ? (pix_bit ? scr_dly[7:4] : scr_dly[3:0]) : text_c);

    wire [3:0]  cur_cidx = border_s2 ? border_col : act_col;
    wire [15:0] cur_rgb  = pal565(cur_cidx);

    // ILI9341 hardware reset, init sequence, and 320x240 RGB565 frame streamer
    reg [2:0]  state;
    reg [20:0] delay_cnt;
    reg [4:0]  init_idx;

    localparam ST_RST_LOW  = 3'd0,
               ST_RST_WAIT = 3'd1,
               ST_INIT     = 3'd2,
               ST_SLP_WAIT = 3'd3,
               ST_IDLE     = 3'd4,
               ST_CMD      = 3'd5,
               ST_PIX_HI   = 3'd6,
               ST_PIX_LO   = 3'd7;

    function [8:0] init_rom(input [4:0] idx);
        case (idx)
            5'd0:  init_rom = {1'b0, 8'h11}; // Sleep Out
            5'd1:  init_rom = {1'b0, 8'h3A}; // Pixel Format Set
            5'd2:  init_rom = {1'b1, 8'h55}; // 16-bit RGB565
            5'd3:  init_rom = {1'b0, 8'h36}; // Memory Access Control
            5'd4:  init_rom = {1'b1, 8'h28}; // Landscape 320x240 (MV=1, BGR=1)
            5'd5:  init_rom = {1'b0, 8'h2A}; // Column Address Set (0..319)
            5'd6:  init_rom = {1'b1, 8'h00};
            5'd7:  init_rom = {1'b1, 8'h00};
            5'd8:  init_rom = {1'b1, 8'h01};
            5'd9:  init_rom = {1'b1, 8'h3F};
            5'd10: init_rom = {1'b0, 8'h2B}; // Page Address Set (0..239)
            5'd11: init_rom = {1'b1, 8'h00};
            5'd12: init_rom = {1'b1, 8'h00};
            5'd13: init_rom = {1'b1, 8'h00};
            5'd14: init_rom = {1'b1, 8'hEF};
            5'd15: init_rom = {1'b0, 8'h35}; // Tearing Effect Line ON (VSYNC)
            5'd16: init_rom = {1'b1, 8'h00};
            5'd17: init_rom = {1'b0, 8'h29}; // Display ON
            default: init_rom = {1'b0, 8'h00};
        endcase
    endfunction

    wire [8:0] cur_init = init_rom(init_idx);

    always @(posedge clk) begin
        if (rst) begin
            state       <= ST_RST_LOW;
            delay_cnt   <= 21'd30_000;
            init_idx    <= 5'd0;
            lcd_rst_n   <= 1'b0;
            wr_pulse    <= 1'b0;
            lcd_rs      <= 1'b0;
            lcd_d       <= 8'h00;
            px          <= 9'd0;
            py          <= 8'd0;
            latched_rgb <= 16'h0000;
        end else begin
            case (state)
                ST_RST_LOW: begin
                    wr_pulse  <= 1'b0;
                    lcd_rst_n <= 1'b0;
                    if (delay_cnt == 21'd0) begin
                        lcd_rst_n <= 1'b1;
                        delay_cnt <= 21'd1_800_000;
                        state     <= ST_RST_WAIT;
                    end else begin
                        delay_cnt <= delay_cnt - 21'd1;
                    end
                end

                ST_RST_WAIT: begin
                    wr_pulse <= 1'b0;
                    if (delay_cnt == 21'd0) begin
                        init_idx <= 5'd0;
                        state    <= ST_INIT;
                    end else begin
                        delay_cnt <= delay_cnt - 21'd1;
                    end
                end

                ST_INIT: begin
                    {lcd_rs, lcd_d} <= cur_init;
                    wr_pulse        <= 1'b1;
                    if (init_idx == 5'd0) begin
                        init_idx  <= 5'd1;
                        delay_cnt <= 21'd1_800_000;
                        state     <= ST_SLP_WAIT;
                    end else if (init_idx == 5'd17) begin
                        state     <= ST_IDLE;
                    end else begin
                        init_idx  <= init_idx + 5'd1;
                    end
                end

                ST_SLP_WAIT: begin
                    wr_pulse <= 1'b0;
                    if (delay_cnt == 21'd0) begin
                        state <= ST_INIT;
                    end else begin
                        delay_cnt <= delay_cnt - 21'd1;
                    end
                end

                ST_IDLE: begin
                    wr_pulse <= 1'b0;
                    if (vsync_rise) begin
                        px       <= 9'd0;
                        py       <= 8'd0;
                        lcd_rs   <= 1'b0;
                        lcd_d    <= 8'h2C;
                        wr_pulse <= 1'b1;
                        state    <= ST_CMD;
                    end
                end

                ST_CMD: begin
                    latched_rgb <= cur_rgb;
                    lcd_rs      <= 1'b1;
                    lcd_d       <= cur_rgb[15:8];
                    wr_pulse    <= 1'b1;
                    state       <= ST_PIX_HI;
                end

                ST_PIX_HI: begin
                    lcd_rs   <= 1'b1;
                    lcd_d    <= latched_rgb[7:0];
                    wr_pulse <= 1'b1;

                    if (px == 9'd319) begin
                        px <= 9'd0;
                        if (py == 8'd239) begin
                            py    <= 8'd0;
                            state <= ST_IDLE;
                        end else begin
                            py    <= py + 8'd1;
                            state <= ST_PIX_LO;
                        end
                    end else begin
                        px    <= px + 9'd1;
                        state <= ST_PIX_LO;
                    end
                end

                ST_PIX_LO: begin
                    latched_rgb <= cur_rgb;
                    lcd_rs      <= 1'b1;
                    lcd_d       <= cur_rgb[15:8];
                    wr_pulse    <= 1'b1;
                    state       <= ST_PIX_HI;
                end
            endcase
        end
    end

endmodule
