`default_nettype none

module cia6526 (
    input  wire       clk,
    input  wire       rst,
    input  wire       cpu_ce,
    input  wire       cs,
    input  wire       we,
    input  wire [3:0] addr,
    input  wire [7:0] din,
    output reg  [7:0] dout,
    output wire       irq,
    input wire  [7:0] pra_in,
    input wire  [7:0] prb_in,
    output reg  [7:0] pra_out,
    output reg  [7:0] prb_out
);

    reg [15:0] ta_cnt, ta_latch;
    reg [15:0] tb_cnt, tb_latch;
    reg [7:0]  cra, crb;
    reg [4:0]  icr_data, icr_mask;
    reg [7:0]  ddra, ddrb;

    assign irq = |(icr_data & icr_mask);

    always @(posedge clk) begin
        if (rst) begin
            ta_cnt   <= 16'hFFFF;
            ta_latch <= 16'hFFFF;
            tb_cnt   <= 16'hFFFF;
            tb_latch <= 16'hFFFF;
            cra      <= 8'h00;
            crb      <= 8'h00;
            icr_data <= 5'd0;
            icr_mask <= 5'd0;
            pra_out  <= 8'hFF;
            prb_out  <= 8'hFF;
            ddra     <= 8'h00;
            ddrb     <= 8'h00;
        end else if (cpu_ce) begin
            // Timer A
            if (cra[0]) begin
                if (ta_cnt == 16'd0) begin
                    ta_cnt      <= ta_latch;
                    icr_data[0] <= 1'b1;
                    if (cra[3]) cra[0] <= 1'b0;
                end else begin
                    ta_cnt <= ta_cnt - 16'd1;
                end
            end

            // Timer B (counts phi2 cycles unless crb[6:5] == 2'b10 for Timer A underflows)
            if (crb[0]) begin
                if (crb[6:5] == 2'b10) begin
                    if (cra[0] && (ta_cnt == 16'd0)) begin
                        if (tb_cnt == 16'd0) begin
                            tb_cnt      <= tb_latch;
                            icr_data[1] <= 1'b1;
                            if (crb[3]) crb[0] <= 1'b0;
                        end else begin
                            tb_cnt <= tb_cnt - 16'd1;
                        end
                    end
                end else begin
                    if (tb_cnt == 16'd0) begin
                        tb_cnt      <= tb_latch;
                        icr_data[1] <= 1'b1;
                        if (crb[3]) crb[0] <= 1'b0;
                    end else begin
                        tb_cnt <= tb_cnt - 16'd1;
                    end
                end
            end

            // CPU Register Access ($0-$F)
            if (cs) begin
                if (we) begin
                    case (addr)
                        4'h0: pra_out       <= din;
                        4'h1: prb_out       <= din;
                        4'h2: ddra          <= din;
                        4'h3: ddrb          <= din;
                        4'h4: ta_latch[7:0] <= din;
                        4'h5: begin
                            ta_latch[15:8] <= din;
                            if (!cra[0]) ta_cnt <= {din, ta_latch[7:0]};
                        end
                        4'h6: tb_latch[7:0] <= din;
                        4'h7: begin
                            tb_latch[15:8] <= din;
                            if (!crb[0]) tb_cnt <= {din, tb_latch[7:0]};
                        end
                        4'hD: begin
                            if (din[7]) icr_mask <= icr_mask | din[4:0];
                            else        icr_mask <= icr_mask & ~din[4:0];
                        end
                        4'hE: begin
                            cra <= din;
                            if (din[4]) ta_cnt <= ta_latch;
                        end
                        4'hF: begin
                            crb <= din;
                            if (din[4]) tb_cnt <= tb_latch;
                        end
                        default: ;
                    endcase
                end else if (addr == 4'hD) begin
                    icr_data <= 5'd0;
                end
            end
        end
    end

    always @(*) begin
        case (addr)
            4'h0: dout = ((pra_out & ddra) | (~ddra)) & pra_in;
            4'h1: dout = ((prb_out & ddrb) | (~ddrb)) & prb_in;
            4'h2:    dout = ddra;
            4'h3:    dout = ddrb;
            4'h4:    dout = ta_cnt[7:0];
            4'h5:    dout = ta_cnt[15:8];
            4'h6:    dout = tb_cnt[7:0];
            4'h7:    dout = tb_cnt[15:8];
            4'hD:    dout = {irq, 2'b00, icr_data};
            4'hE:    dout = cra;
            4'hF:    dout = crb;
            default: dout = 8'h00;
        endcase
    end

endmodule
