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
    output wire       irq,
    output reg  [3:0] border_col,
    output reg  [3:0] bg0_col,
    output reg  [3:0] bg1_col,
    output reg  [3:0] bg2_col,
    output reg  [3:0] bg3_col,
    output reg  [7:0] d018,
    output wire       bmm,
    output wire       ecm,
    output wire       mcm
);

    reg [5:0] cyc;        // 0..62 (63 cycles per PAL scanline)
    reg [8:0] raster;     // 0..311 (312 scanlines per PAL frame = 19,656 cycles = 50.00 Hz)
    reg [8:0] raster_cmp; // 9-bit target raster line from $D011[7] and $D012
    reg [6:0] ctrl1_lo;   // $D011[6:0] (default $1B = 7'b0011011)
    reg [7:0] ctrl2;      // $D016 (default $08)
    reg       irst;       // $D019[0]: raster IRQ status latch (write-1-to-clear)
    reg       erst;       // $D01A[0]: raster IRQ enable

    assign irq = irst & erst;
    assign bmm = ctrl1_lo[5]; // $D011 bit 5: Bitmap Mode
    assign ecm = ctrl1_lo[6]; // $D011 bit 6: Extended Background Color Mode
    assign mcm = ctrl2[4];    // $D016 bit 4: Multicolor Mode

    wire [8:0] next_raster = (raster == 9'd311) ? 9'd0 : (raster + 9'd1);

    always @(posedge clk) begin
        if (rst) begin
            cyc        <= 6'd0;
            raster     <= 9'd0;
            raster_cmp <= 9'd0;
            ctrl1_lo   <= 7'b0011011;
            ctrl2      <= 8'h08;
            irst       <= 1'b0;
            erst       <= 1'b0;
            border_col <= 4'hE; // C64 default light blue border
            bg0_col     <= 4'h6; // C64 default blue background
            bg1_col    <= 4'h0;
            bg2_col    <= 4'h0;
            bg3_col    <= 4'h0;
            d018       <= 8'h14;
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
                    6'h12: raster_cmp[7:0] <= din;
                    6'h16: ctrl2           <= din;
                    6'h18: d018            <= din;
                    6'h19: if (din[0]) irst <= 1'b0;
                    6'h1A: erst            <= din[0];
                    6'h20: border_col      <= din[3:0];
                    6'h21: bg0_col         <= din[3:0];
                    6'h22: bg1_col         <= din[3:0];
                    6'h23: bg2_col         <= din[3:0];
                    6'h24: bg3_col         <= din[3:0];
                    default: ;
                endcase
            end
        end
    end

    always @(*) begin
        case (addr)
            6'h11:   dout = {raster[8], ctrl1_lo};
            6'h12:   dout = raster[7:0];
            6'h16:   dout = {2'b11, ctrl2[5:0]};
            6'h18:   dout = d018;
            6'h19:   dout = {irq, 3'b111, 3'b000, irst};
            6'h1A:   dout = {4'b1111, 3'b000, erst};
            6'h20:   dout = {4'b1111, border_col};
            6'h21:   dout = {4'b1111, bg0_col};
            6'h22:   dout = {4'b1111, bg1_col};
            6'h23:   dout = {4'b1111, bg2_col};
            6'h24:   dout = {4'b1111, bg3_col};
            default: dout = 8'h00;
        endcase
    end

endmodule
