`default_nettype none

module c64_soc (
    input  wire        clk,
    input  wire        rst,

    input  wire [15:0] wb_addr,
    input  wire [31:0] wb_wdata,
    output reg  [31:0] wb_rdata,
    input  wire        wb_we,
    input  wire        wb_cyc,
    output reg         wb_ack,

    output wire [7:0]  uart_data,
    output wire        uart_valid,
    input  wire        uart_ack,
    input  wire [15:0]  btn_rpt_state,

    // MCH2022 parallel LCD pins
    output wire [7:0]  lcd_d,
    output wire        lcd_rs,
    output wire        lcd_wr_n,
    output wire        lcd_cs_n,
    output wire        lcd_rst_n,
    input  wire        lcd_fmark
);

    // ---- 1.000 MHz System Timing & Reset ----
    reg [4:0] slot;
    always @(posedge clk) begin
        if (rst || slot == 5'd14)
            slot <= 5'd0;
        else
            slot <= slot + 5'd1;
    end

    wire phi2_high = (slot >= 5'd7);
    wire cpu_ce    = (slot == 5'd2);

    reg c64_reset_reg;
    initial c64_reset_reg = 1'b1;

    wire c64_rst = rst | c64_reset_reg;

    // ---- 2. CPU Execution Telemetry ----
    wire [15:0] cpu_ab;

    // ---- 3. MOS 6510 CPU ----
    wire [7:0] cpu_do;
    wire       cpu_rw_n;
    wire       cpu_we = ~cpu_rw_n;
    reg  [7:0] cpu_di;
    wire [5:0] p_out, p_drive;
    wire [5:0] p_pins = (p_out & p_drive) | (6'b000111 & ~p_drive);

    wire cia1_irq, vic_irq;
    wire c64_irq = cia1_irq | vic_irq;

    cpu6510 #(
        .PHI2_DELAY   (0),
        .PORT_FALLOFF (350000),
        .EXT_CAP      (1)
    ) cpu6510_I (
        .clk       (clk),
        .phi0      (phi2_high),
        .res_n     (~c64_rst),
        .rdy       (1'b1),
        .irq_n     (~c64_irq),
        .nmi_n     (~cia2_nmi),
        .aec       (1'b1),
        .a         (cpu_ab),
        .rw        (cpu_rw_n),
        .phi2      (),
        .d_in      (cpu_di),
        .d_out     (cpu_do),
        .d_drive   (),
        .p_in      (p_pins),
        .cap_d     (cpu_di),
        .cap_p     (p_pins),
        .cap_irq_n (~c64_irq),
        .cap_nmi_n (~cia2_nmi),
        .p3_live   (1'b0),
        .spi_cs_n  (),
        .wb_boot   (),
        .wb_sel    (),
        .p_out     (p_out),
        .p_drive   (p_drive),
        .trc_byte  (8'h00)
    );

    // ---- 4. PLA Address Decoding ----
    wire cs_ram, cs_basic, cs_kernal, cs_char, cs_io;

    c64_pla pla_I (
        .addr      (cpu_ab),
        .we        (cpu_we),
        .p_pins    (p_pins[2:0]),
        .cs_ram    (cs_ram),
        .cs_basic  (cs_basic),
        .cs_kernal (cs_kernal),
        .cs_char   (cs_char),
        .cs_io     (cs_io)
    );

    // ---- 5. 64 KB RAM + 32 KB ROM (SPRAM) ----
    reg  [1:0]  wb_state;
    wire        use_wb      = (wb_state != 2'd0);
    wire        wb_half     = (wb_state == 2'd2) || (wb_state == 2'd3);
    wire        cpu_ram_we  = phi2_high && cpu_we && cs_ram &&
                              (cpu_ab[15:1] != 15'd0) && (slot == 5'd10);
    wire        wb_ram_we   = wb_we && ((wb_state == 2'd1) || (wb_state == 2'd2));
    wire [7:0]  mem_rdata;
    wire [15:0] wb_mem_half;

    c64_mem mem_I (
        .clk           (clk),
        .cpu_ab        (cpu_ab),
        .cpu_do        (cpu_do),
        .cpu_we_strobe (cpu_ram_we),
        .cs_ram        (cs_ram),
        .cs_basic      (cs_basic),
        .cs_kernal     (cs_kernal),
        .cpu_rdata     (mem_rdata),
        .use_wb        (use_wb),
        .wb_half       (wb_half),
        .wb_we_strobe  (wb_ram_we),
        .wb_addr       (wb_addr[14:0]),
        .wb_wdata      (wb_wdata),
        .wb_rdata_half (wb_mem_half)
    );

	// ---- 6. CIA 1 ($DC00-$DCFF -> IRQ) & CIA 2 ($DD00-$DDFF -> NMI) ----
    wire       cs_cia1 = cs_io && (cpu_ab[11:8] == 4'hC);
    wire [7:0] cia1_rdata;
	// C64 Joystick
	wire      joy_up    = btn_rpt_state[1];
	wire      joy_down  = btn_rpt_state[0];
	wire      joy_left  = btn_rpt_state[2];
	wire      joy_right = btn_rpt_state[3];
	wire      joy_fire  = btn_rpt_state[9] | btn_rpt_state[8]; // BTN_A or BTN_START
	wire [7:0] joy_pins = ~{3'b000, joy_fire, joy_right, joy_left, joy_down, joy_up};


    cia6526 cia1 (
        .clk    (clk),
        .rst    (c64_rst),
        .cpu_ce (cpu_ce),
        .cs     (cs_cia1),
        .we     (cpu_we),
        .addr   (cpu_ab[3:0]),
        .din    (cpu_do),
        .dout   (cia1_rdata),
        .irq    (cia1_irq),
        .pra_out (),
        .prb_out (),
        .pra_in  (joy_pins),
        .prb_in  (joy_pins)
    );

    wire       cs_cia2 = cs_io && (cpu_ab[11:8] == 4'hD);
    wire [7:0] cia2_rdata;
    wire       cia2_nmi;
    wire [7:0] cia2_pra;
    cia6526 cia2 (
        .clk     (clk),
        .rst     (c64_rst),
        .cpu_ce  (cpu_ce),
        .cs      (cs_cia2),
        .we      (cpu_we),
        .addr    (cpu_ab[3:0]),
        .din     (cpu_do),
        .dout    (cia2_rdata),
        .irq     (cia2_nmi),
        .pra_out (cia2_pra),
        .prb_out (),
        .pra_in  (8'hFF),
        .prb_in  (8'hFF)
    );

    // ---- 7. VIC-II ($D000-$D0FF) ----
    wire       cs_vic = cs_io && (cpu_ab[11:8] == 4'h0);
    wire [7:0] vic_rdata;
    wire [3:0] border_col, bg0_col, bg1_col, bg2_col, bg3_col;
    wire [7:0] d018;
    wire       bmm, ecm, mcm;

    vic6569 vic (
        .clk        (clk),
        .rst        (c64_rst),
        .cpu_ce     (cpu_ce),
        .cs         (cs_vic),
        .we         (cpu_we),
        .addr       (cpu_ab[5:0]),
        .din        (cpu_do),
        .dout       (vic_rdata),
        .irq        (vic_irq),
        .border_col (border_col),
        .bg0_col    (bg0_col),
        .bg1_col    (bg1_col),
        .bg2_col    (bg2_col),
        .bg3_col    (bg3_col),
        .d018       (d018),
        .bmm        (bmm),
        .ecm        (ecm),
        .mcm        (mcm)
    );

    // ---- 8. ILI9341 320x240 LCD Display Controller ----
    wire scr_we = (slot == 5'd10) && cpu_we && cs_ram &&
                  (cpu_ab >= 16'h0400) && (cpu_ab <= 16'h07E7);
    wire       cs_color = cs_io && (cpu_ab >= 16'hD800) && (cpu_ab <= 16'hDBE7);
    wire       col_we   = (slot == 5'd10) && cpu_we && cs_color;
    wire [3:0] col_rdata;

    // Snoop Wishbone writes to Char ROM ($34000-$34FFF -> wb_addr[14:11] == 4'b1100)
    wire        chr_we    = use_wb && wb_we && (wb_addr[14:10] == 5'b10100) &&
                            ((wb_state == 2'd1) || (wb_state == 2'd2));
    wire [11:0] chr_waddr = {wb_addr[9:0], wb_half};
    wire [15:0] chr_wdata = wb_half ? wb_wdata[31:16] : wb_wdata[15:0];
    wire cpu_we_ram = (slot == 5'd10) && cpu_we && cs_ram;

    c64_lcd lcd_I (
        .clk         (clk),
        .rst         (rst),
        .cpu_ab      (cpu_ab),
        .cpu_do      (cpu_do),
        .cpu_we_ram  (cpu_we_ram),
        .col_we      (col_we),
        .chr_we      (chr_we),
        .chr_waddr   (chr_waddr),
        .chr_wdata   (chr_wdata),
        .border_col  (border_col),
        .bg0_col    (bg0_col),
        .bg1_col    (bg1_col),
        .bg2_col    (bg2_col),
        .bg3_col    (bg3_col),
        .d018       (d018),
        .bmm        (bmm),
        .ecm        (ecm),
        .mcm        (mcm),
        .cia2_bank_n (cia2_pra[1:0]),
        .col_rdata   (col_rdata),
        .wb_ram_we   (wb_ram_we),
        .wb_half     (wb_half),
        .wb_addr     (wb_addr),
        .wb_wdata    (wb_wdata),
        .lcd_d       (lcd_d),
        .lcd_rs      (lcd_rs),
        .lcd_wr_n    (lcd_wr_n),
        .lcd_cs_n    (lcd_cs_n),
        .lcd_rst_n   (lcd_rst_n),
        .lcd_fmark   (lcd_fmark)
    );

    // ---- 9. SID ($D400-$D418) UART Streamer ----
    wire sid_we_strobe = (slot == 5'd10) && cpu_we && cs_io && (cpu_ab[11:8] == 4'h4);

    sid_uart_streamer sid_I (
        .clk        (clk),
        .rst        (c64_rst),
        .we_strobe  (sid_we_strobe),
        .reg_addr   (cpu_ab[4:0]),
        .reg_val    (cpu_do),
        .uart_data  (uart_data),
        .uart_valid (uart_valid),
        .uart_ack   (uart_ack)
    );

    // ---- 10. CPU Data Bus Read Mux ----
    always @(posedge clk) begin
        if (slot == 5'd13) begin
            if (cs_vic)        cpu_di <= vic_rdata;
            else if (cs_cia1)  cpu_di <= cia1_rdata;
			else if (cs_cia2)  cpu_di <= cia2_rdata;
			else if (cs_color) cpu_di <= {4'hF, col_rdata};
            else if (cs_io)    cpu_di <= 8'h00;
            else               cpu_di <= mem_rdata;
        end
    end

    // ---- 11. Wishbone Host Interface ----
    always @(posedge clk) begin
        if (rst) begin
            wb_ack        <= 1'b0;
            wb_state      <= 2'd0;
            c64_reset_reg <= 1'b1;
        end else begin
            wb_ack <= 1'b0;
            if (wb_cyc && !wb_ack) begin
                if (!wb_addr[15]) begin
                    if (wb_we) c64_reset_reg <= wb_wdata[0];
                    wb_rdata <= 31'd0;
                    wb_ack   <= 1'b1;
                end else begin
                    case (wb_state)
                        2'd0: if (!phi2_high && (slot <= 5'd2)) wb_state <= 2'd1;
                        2'd1: wb_state <= 2'd2;
                        2'd2: begin
                            wb_rdata[15:0] <= wb_mem_half;
                            wb_state       <= 2'd3;
                        end
                        2'd3: begin
                            wb_rdata[31:16] <= wb_mem_half;
                            wb_state        <= 2'd0;
                            wb_ack          <= 1'b1;
                        end
                    endcase
                end
            end else begin
                wb_state <= 2'd0;
            end
        end
    end

endmodule