`default_nettype none

module sid_uart_streamer (
    input  wire       clk,
    input  wire       rst,
    input  wire       we_strobe,
    input  wire [4:0] reg_addr,
    input  wire [7:0] reg_val,
    output reg  [7:0] uart_data,
    output reg        uart_valid,
    input  wire       uart_ack
);

    reg [12:0] fifo [0:31]; // {reg_addr[4:0], reg_val[7:0]}
    reg [4:0]  wptr, rptr;
    wire       fifo_empty = (wptr == rptr);
    wire [4:0] wptr_next  = wptr + 5'd1;

    always @(posedge clk) begin
        if (rst) begin
            wptr <= 5'd0;
        end else if (we_strobe && (reg_addr <= 5'd24) && (wptr_next != rptr)) begin
            fifo[wptr] <= {reg_addr, reg_val};
            wptr       <= wptr_next;
        end
    end

    // 3-byte packet serializer: byte 0 = 0xFF (sync), byte 1 = reg (0..24), byte 2 = val
    reg [1:0]  tx_phase;
    reg [12:0] cur_pkt;

    always @(posedge clk) begin
        if (rst) begin
            rptr       <= 5'd0;
            tx_phase   <= 2'd0;
            uart_valid <= 1'b0;
            uart_data  <= 8'h00;
        end else begin
            if (!uart_valid) begin
                case (tx_phase)
                    2'd0: begin
                        if (!fifo_empty) begin
                            cur_pkt    <= fifo[rptr];
                            rptr       <= rptr + 5'd1;
                            uart_data  <= 8'hFF;
                            uart_valid <= 1'b1;
                            tx_phase   <= 2'd1;
                        end
                    end
                    2'd1: begin
                        uart_data  <= {3'd0, cur_pkt[12:8]};
                        uart_valid <= 1'b1;
                        tx_phase   <= 2'd2;
                    end
                    2'd2: begin
                        uart_data  <= cur_pkt[7:0];
                        uart_valid <= 1'b1;
                        tx_phase   <= 2'd0;
                    end
                    default: tx_phase <= 2'd0;
                endcase
            end else if (uart_ack) begin
                uart_valid <= 1'b0;
            end
        end
    end

endmodule
