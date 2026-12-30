`default_nettype none

module c64_mem (
    input  wire        clk,

    // CPU side
    input  wire [15:0] cpu_ab,
    input  wire [7:0]  cpu_do,
    input  wire        cpu_we_strobe, // (phi2_high && cpu_we && cs_ram && (cpu_ab[15:1] != 15'd0) && (slot == 5'd10))
    input  wire        cs_ram,
    input  wire        cs_basic,
    input  wire        cs_kernal,
    output wire [7:0]  cpu_rdata,

    // Wishbone side
    input  wire        use_wb,
    input  wire        wb_half,
    input  wire        wb_we_strobe,  // (wb_we && ((wb_state == 2'd1) || (wb_state == 2'd2)))
    input  wire [14:0] wb_addr,       // wb_addr[14:0] word address
    input  wire [31:0] wb_wdata,
    output wire [15:0] wb_rdata_half
);

    wire [14:0] cpu_rom_baddr = cs_basic  ? {2'b00, cpu_ab[12:0]} :
                                cs_kernal ? {2'b01, cpu_ab[12:0]} :
                                            {3'b100, cpu_ab[11:0]};

    wire [13:0] spram_waddr  = use_wb ? {wb_addr[12:0], wb_half} :
                                        (cs_ram ? cpu_ab[14:1] : cpu_rom_baddr[14:1]);
    wire [15:0] spram_din    = use_wb ? (wb_half ? wb_wdata[31:16] : wb_wdata[15:0]) :
                                        {cpu_do, cpu_do};
    wire [3:0]  spram_maskwe = use_wb ? 4'b1111 :
                                        (cpu_ab[0] ? 4'b1100 : 4'b0011);

    wire mux_is_rom  = use_wb ? wb_addr[14] : !cs_ram;
    wire mux_baddr15 = use_wb ? wb_addr[13] : cpu_ab[15];
    wire mux_we      = use_wb ? wb_we_strobe : cpu_we_strobe;

    wire [15:0] ram0_dout, ram1_dout, rom_dout;

    SB_SPRAM256KA spram_ram0 (
        .ADDRESS(spram_waddr), .DATAIN(spram_din), .MASKWREN(spram_maskwe),
        .WREN(mux_we && !mux_is_rom && !mux_baddr15),
        .CHIPSELECT(1'b1), .CLOCK(clk), .STANDBY(1'b0), .SLEEP(1'b0), .POWEROFF(1'b1),
        .DATAOUT(ram0_dout)
    );

    SB_SPRAM256KA spram_ram1 (
        .ADDRESS(spram_waddr), .DATAIN(spram_din), .MASKWREN(spram_maskwe),
        .WREN(mux_we && !mux_is_rom && mux_baddr15),
        .CHIPSELECT(1'b1), .CLOCK(clk), .STANDBY(1'b0), .SLEEP(1'b0), .POWEROFF(1'b1),
        .DATAOUT(ram1_dout)
    );

    SB_SPRAM256KA spram_rom (
        .ADDRESS(spram_waddr), .DATAIN(spram_din), .MASKWREN(spram_maskwe),
        .WREN(mux_we && mux_is_rom),
        .CHIPSELECT(1'b1), .CLOCK(clk), .STANDBY(1'b0), .SLEEP(1'b0), .POWEROFF(1'b1),
        .DATAOUT(rom_dout)
    );

    wire [15:0] sel_word = mux_is_rom  ? rom_dout  :
                           mux_baddr15 ? ram1_dout : ram0_dout;

    assign cpu_rdata     = cpu_ab[0] ? sel_word[15:8] : sel_word[7:0];
    assign wb_rdata_half = sel_word;

endmodule
