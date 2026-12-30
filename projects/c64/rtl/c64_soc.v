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
		output reg  [7:0]  uart_data,
		output reg         uart_valid,
		input  wire        uart_ack
);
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
	wire [15:0] cpu_ab;
	wire [7:0]  cpu_do;
	wire        cpu_rw_n;
	wire        cpu_we = ~cpu_rw_n;
	reg  [7:0]  cpu_di;
	wire        cia1_irq;
	wire [5:0]  p_out, p_drive;
	wire [5:0] p_pins = (p_out & p_drive) | (6'b000111 & ~p_drive);

reg [15:0] step_cnt;
reg [15:0] last_nonzero_ab;
always @(posedge clk) begin
    if (rst | c64_reset_reg) begin
        step_cnt <= 16'd0;
        last_nonzero_ab <= 16'd0;
    end else if (cpu_ce) begin
        step_cnt <= step_cnt + 16'd1;
        if (cpu_ab != 16'd0)
            last_nonzero_ab <= cpu_ab;
    end
end


	cpu6510 #(
		.PHI2_DELAY   (0),
		.PORT_FALLOFF (350000),
		.EXT_CAP      (1)
	) cpu6510_I (
		.clk       (clk),
		.phi0      (phi2_high),
		.res_n     (~(rst | c64_reset_reg)),
		.rdy       (1'b1),
		.irq_n     (~cia1_irq),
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
		.cap_irq_n (~cia1_irq),
		.cap_nmi_n (1'b1),
		.p3_live   (1'b0),
		.spi_cs_n  (),
		.wb_boot   (),
		.wb_sel    (),
		.p_out     (p_out),
		.p_drive   (p_drive),
		.trc_byte  (8'h00)
	);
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
	wire [14:0] cpu_rom_baddr = cs_basic  ? {2'b00, cpu_ab[12:0]} :
	cs_kernal ? {2'b01, cpu_ab[12:0]} :
	{3'b100, cpu_ab[11:0]};
	reg [1:0] wb_state;
	wire      use_wb      = (wb_state != 2'd0);
	wire      wb_half     = (wb_state == 2'd2) || (wb_state == 2'd3);
	wire [13:0] spram_waddr  = use_wb ? {wb_addr[12:0], wb_half} :
	(cs_ram ? cpu_ab[14:1] : cpu_rom_baddr[14:1]);
	wire [15:0] spram_din    = use_wb ? (wb_half ? wb_wdata[31:16] : wb_wdata[15:0]) :
	{cpu_do, cpu_do};
	wire [3:0]  spram_maskwe = use_wb ? 4'b1111 :
	(cpu_ab[0] ? 4'b1100 : 4'b0011);
	wire        mux_is_rom   = use_wb ? wb_addr[14] : !cs_ram;
	wire        mux_baddr15  = use_wb ? wb_addr[13] : cpu_ab[15];
	wire        mux_we       = use_wb ? (wb_we && ((wb_state == 2'd1) || (wb_state == 2'd2))) :
	(phi2_high && cpu_we && cs_ram && (cpu_ab[15:1] != 15'd0) && (slot == 5'd10));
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
	wire [7:0]  sel_byte = cpu_ab[0]   ? sel_word[15:8] : sel_word[7:0];
	reg [15:0] cia1_ta_cnt, cia1_ta_latch;
	reg [7:0]  cia1_cra, cia1_icr_data, cia1_icr_mask;
	reg [7:0]  cia1_rdata;
	wire cs_cia1 = cs_io && (cpu_ab[11:8] == 4'hC);
	assign cia1_irq = |(cia1_icr_data & cia1_icr_mask);
	always @(posedge clk) begin
		if (rst | c64_reset_reg) begin
			cia1_ta_cnt   <= 16'hFFFF;
			cia1_ta_latch <= 16'hFFFF;
			cia1_cra      <= 8'h00;
			cia1_icr_data <= 8'h00;
			cia1_icr_mask <= 8'h00;
		end else if (cpu_ce) begin
			if (cia1_cra[0]) begin
				if (cia1_ta_cnt == 16'd0) begin
					cia1_ta_cnt      <= cia1_ta_latch;
					cia1_icr_data[0] <= 1'b1;
					if (cia1_cra[3]) cia1_cra[0] <= 1'b0;
				end else begin
					cia1_ta_cnt <= cia1_ta_cnt - 16'd1;
				end
			end
			if (cs_cia1) begin
				if (cpu_we) begin
					case (cpu_ab[3:0])
						4'h4: cia1_ta_latch[7:0]  <= cpu_do;
						4'h5: cia1_ta_latch[15:8] <= cpu_do;
						4'hD: begin
							if (cpu_do[7]) cia1_icr_mask <= cia1_icr_mask | cpu_do[4:0];
							else           cia1_icr_mask <= cia1_icr_mask & ~cpu_do[4:0];
						end
						4'hE: begin
							cia1_cra <= cpu_do;
							if (cpu_do[4]) cia1_ta_cnt <= cia1_ta_latch;
						end
						default: ;
					endcase
				end else if (cpu_ab[3:0] == 4'hD) begin
					cia1_icr_data <= 8'h00;
				end
			end
		end
	end
	always @(*) begin
		case (cpu_ab[3:0])
			4'h0, 4'h1: cia1_rdata = 8'hFF;
			4'h4:       cia1_rdata = cia1_ta_cnt[7:0];
			4'h5:       cia1_rdata = cia1_ta_cnt[15:8];
			4'hD:       cia1_rdata = {cia1_irq, 2'b00, cia1_icr_data[4:0]};
			4'hE:       cia1_rdata = cia1_cra;
			default:    cia1_rdata = 8'h00;
		endcase
	end
	// ---- PAL VIC-II Raster Counter ($D011 bit 7 = raster[8], $D012 = raster[7:0]) ----
	reg [5:0] vic_cyc;    // 0..62 (63 cycles per PAL scanline)
	reg [8:0] vic_raster; // 0..311 (312 scanlines per PAL frame = 19,656 cycles = 50.00 Hz)
	wire      cs_vic = cs_io && (cpu_ab[11:8] == 4'h0);

	always @(posedge clk) begin
		if (rst | c64_reset_reg) begin
			vic_cyc    <= 6'd0;
			vic_raster <= 9'd0;
		end else if (cpu_ce) begin
			if (vic_cyc == 6'd62) begin
				vic_cyc <= 6'd0;
				if (vic_raster == 9'd311)
					vic_raster <= 9'd0;
				else
					vic_raster <= vic_raster + 9'd1;
			end else begin
				vic_cyc <= vic_cyc + 6'd1;
			end
		end
	end

	wire [7:0] vic_rdata = (cpu_ab[5:0] == 6'h11) ? {vic_raster[8], 7'b0011011} :
	                       (cpu_ab[5:0] == 6'h12) ? vic_raster[7:0] : 8'h00;

	always @(posedge clk) begin
		if (slot == 5'd13) begin
			if (cs_vic)       cpu_di <= vic_rdata;
			else if (cs_cia1) cpu_di <= cia1_rdata;
			else if (cs_io)   cpu_di <= 8'h00;
			else              cpu_di <= sel_byte;
		end
	end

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
							wb_rdata[15:0] <= sel_word;
							wb_state       <= 2'd3;
						end
						2'd3: begin
							wb_rdata[31:16] <= sel_word;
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
	// ---- SID ($D400-$D418) Write Capture FIFO -> 1 MBaud UART ([0xFF, reg, val]) ----
	wire sid_write = (slot == 5'd10) && cpu_we && cs_io &&
	                 (cpu_ab[11:8] == 4'h4) && (cpu_ab[4:0] <= 5'd24);

	reg [12:0] sid_fifo [0:31]; // {reg_addr[4:0], reg_val[7:0]}
	reg [4:0]  sid_wptr, sid_rptr;
	wire       sid_fifo_empty = (sid_wptr == sid_rptr);
	wire [4:0] sid_wptr_next  = sid_wptr + 5'd1;

	always @(posedge clk) begin
		if (rst | c64_reset_reg) begin
			sid_wptr <= 5'd0;
		end else if (sid_write && (sid_wptr_next != sid_rptr)) begin
			sid_fifo[sid_wptr] <= {cpu_ab[4:0], cpu_do};
			sid_wptr           <= sid_wptr_next;
		end
	end

	// 3-byte packet serializer: byte 0 = 0xFF (sync), byte 1 = reg (0..24), byte 2 = val
	reg [1:0]  sid_tx_phase;
	reg [12:0] sid_cur_pkt;

	always @(posedge clk) begin
		if (rst | c64_reset_reg) begin
			sid_rptr     <= 5'd0;
			sid_tx_phase <= 2'd0;
			uart_valid   <= 1'b0;
			uart_data    <= 8'h00;
		end else begin
			if (!uart_valid) begin
				case (sid_tx_phase)
					2'd0: begin
						if (!sid_fifo_empty) begin
							sid_cur_pkt  <= sid_fifo[sid_rptr];
							sid_rptr     <= sid_rptr + 5'd1;
							uart_data    <= 8'hFF; // Sync header (reg <= 24 never equals 0xFF)
							uart_valid   <= 1'b1;
							sid_tx_phase <= 2'd1;
						end
					end
					2'd1: begin
						uart_data    <= {3'd0, sid_cur_pkt[12:8]};
						uart_valid   <= 1'b1;
						sid_tx_phase <= 2'd2;
					end
					2'd2: begin
						uart_data    <= sid_cur_pkt[7:0];
						uart_valid   <= 1'b1;
						sid_tx_phase <= 2'd0;
					end
					default: sid_tx_phase <= 2'd0;
				endcase
			end else if (uart_ack) begin
				uart_valid <= 1'b0;
			end
		end
	end
endmodule
