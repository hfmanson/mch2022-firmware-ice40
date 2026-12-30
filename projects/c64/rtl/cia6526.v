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
    output wire       irq
);

    reg [15:0] ta_cnt, ta_latch;
    reg [7:0]  cra, icr_data, icr_mask;

    assign irq = |(icr_data & icr_mask);

    always @(posedge clk) begin
        if (rst) begin
            ta_cnt   <= 16'hFFFF;
            ta_latch <= 16'hFFFF;
            cra      <= 8'h00;
            icr_data <= 8'h00;
            icr_mask <= 8'h00;
        end else if (cpu_ce) begin
            if (cra[0]) begin
                if (ta_cnt == 16'd0) begin
                    ta_cnt      <= ta_latch;
                    icr_data[0] <= 1'b1;
                    if (cra[3]) cra[0] <= 1'b0;
                end else begin
                    ta_cnt <= ta_cnt - 16'd1;
                end
            end

            if (cs) begin
                if (we) begin
                    case (addr)
                        4'h4: ta_latch[7:0]  <= din;
                        4'h5: ta_latch[15:8] <= din;
                        4'hD: begin
                            if (din[7]) icr_mask <= icr_mask | din[4:0];
                            else        icr_mask <= icr_mask & ~din[4:0];
                        end
                        4'hE: begin
                            cra <= din;
                            if (din[4]) ta_cnt <= ta_latch;
                        end
                        default: ;
                    endcase
                end else if (addr == 4'hD) begin
                    icr_data <= 8'h00;
                end
            end
        end
    end

    always @(*) begin
        case (addr)
            4'h0, 4'h1: dout = 8'hFF;
            4'h4:       dout = ta_cnt[7:0];
            4'h5:       dout = ta_cnt[15:8];
            4'hD:       dout = {irq, 2'b00, icr_data[4:0]};
            4'hE:       dout = cra;
            default:    dout = 8'h00;
        endcase
    end

endmodule
