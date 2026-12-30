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
    input  wire        uart_ack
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
    reg  [15:0] step_cnt;
    reg  [15:0] last_nonzero_ab;

    always @(posedge clk) begin
        if (c64_rst) begin
            step_cnt        <= 16'd0;
            last_nonzero_ab <= 16'd0;
        end else if (cpu_ce) begin
            step_cnt <= step_cnt + 16'd1;
            if (cpu_ab != 16'd0)
                last_nonzero_ab <= cpu_ab;
        end
    end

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
        .nmi_n     (1'b1),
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
        .cap_nmi_n (1'b1),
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

    // ---- 6. CIA 1 ($DC00-$DCFF) ----
    wire       cs_cia1 = cs_io && (cpu_ab[11:8] == 4'hC);
    wire [7:0] cia1_rdata;

    cia6526 cia1 (
        .clk    (clk),
        .rst    (c64_rst),
        .cpu_ce (cpu_ce),
        .cs     (cs_cia1),
        .we     (cpu_we),
        .addr   (cpu_ab[3:0]),
        .din    (cpu_do),
        .dout   (cia1_rdata),
        .irq    (cia1_irq)
    );

    // ---- 7. VIC-II ($D000-$D0FF) ----
    wire       cs_vic = cs_io && (cpu_ab[11:8] == 4'h0);
    wire [7:0] vic_rdata;

    vic6569 vic (
        .clk    (clk),
        .rst    (c64_rst),
        .cpu_ce (cpu_ce),
        .cs     (cs_vic),
        .we     (cpu_we),
        .addr   (cpu_ab[5:0]),
        .din    (cpu_do),
        .dout   (vic_rdata),
        .irq    (vic_irq)
    );

    // ---- 8. SID ($D400-$D418) UART Streamer ----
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

    // ---- 9. CPU Data Bus Read Mux ----
    always @(posedge clk) begin
        if (slot == 5'd13) begin
            if (cs_vic)       cpu_di <= vic_rdata;
            else if (cs_cia1) cpu_di <= cia1_rdata;
            else if (cs_io)   cpu_di <= 8'h00;
            else              cpu_di <= mem_rdata;
        end
    end

    // ---- 10. Wishbone Host Interface ----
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
                    wb_rdata <= {last_nonzero_ab, step_cnt};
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
