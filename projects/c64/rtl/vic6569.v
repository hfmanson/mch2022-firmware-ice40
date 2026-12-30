`default_nettype none

module vic6569 (
    input  wire       clk,
    input  wire       rst,
    input  wire       cpu_ce,
    input  wire       cs,
    input  wire       we,
    input  wire [5:0] addr,
    input  wire [7:0] din,
    output reg  [7:0] dout,
    output wire       irq
);

    reg [5:0] cyc;        // 0..62 (63 cycles per PAL scanline)
    reg [8:0] raster;     // 0..311 (312 scanlines per PAL frame = 19,656 cycles = 50.00 Hz)
    reg [8:0] raster_cmp; // 9-bit target raster line from $D011[7] and $D012
    reg [6:0] ctrl1_lo;   // $D011[6:0] (default $1B = 7'b0011011)
    reg       irst;       // $D019[0]: raster IRQ status latch (write-1-to-clear)
    reg       erst;       // $D01A[0]: raster IRQ enable

    assign irq = irst & erst;

    wire [8:0] next_raster = (raster == 9'd311) ? 9'd0 : (raster + 9'd1);

    always @(posedge clk) begin
        if (rst) begin
            cyc        <= 6'd0;
            raster     <= 9'd0;
            raster_cmp <= 9'd0;
            ctrl1_lo   <= 7'b0011011;
            irst       <= 1'b0;
            erst       <= 1'b0;
        end else if (cpu_ce) begin
            // Advance PAL raster counter (63 cycles/line x 312 lines = 19,656 cycles)
            if (cyc == 6'd62) begin
                cyc    <= 6'd0;
                raster <= next_raster;
                if (next_raster == raster_cmp)
                    irst <= 1'b1;
            end else begin
                cyc <= cyc + 6'd1;
            end

            // CPU register writes ($D000-$D03F)
            if (cs && we) begin
                case (addr)
                    6'h11: begin
                        raster_cmp[8] <= din[7];
                        ctrl1_lo      <= din[6:0];
                    end
                    6'h12: begin
                        raster_cmp[7:0] <= din;
                    end
                    6'h19: begin
                        // VIC-II acknowledges interrupt flags by writing 1 to the bit
                        if (din[0])
                            irst <= 1'b0;
                    end
                    6'h1A: begin
                        erst <= din[0];
                    end
                    default: ;
                endcase
            end
        end
    end

    always @(*) begin
        case (addr)
            6'h11:   dout = {raster[8], ctrl1_lo};
            6'h12:   dout = raster[7:0];
            6'h19:   dout = {irq, 3'b111, 3'b000, irst};
            6'h1A:   dout = {4'b1111, 3'b000, erst};
            default: dout = 8'h00;
        endcase
    end

endmodule
