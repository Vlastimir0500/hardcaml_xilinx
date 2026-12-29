(* [Ram_port_with_clear] must enable the write of every byte while it clears the RAM. *)
open! Import

let%expect_test "all byte enables are set while clearing" =
  let circuit =
    let open Signal in
    let port : _ Ram_port.t =
      { address = input "address" 2
      ; data = input "data" 32
      ; read_enable = input "read_enable" 1
      ; write_enable = input "write_enable" 4
      }
    in
    let t =
      Ram_port_with_clear.create
        ~scope:(Scope.create ~flatten_design:true ())
        ~clear_to:(input "clear_to" 32)
        ~clear:(input "clear" 1)
        ~clock:(input "clock" 1)
        ~size:4
        ~port
    in
    Circuit.create_exn
      ~name:"port"
      [ output "we" t.port.write_enable; output "busy" t.clear_busy ]
  in
  let sim = Cyclesim.create circuit in
  Cyclesim.in_port sim "clear" := Bits.vdd;
  Cyclesim.cycle sim;
  Cyclesim.in_port sim "clear" := Bits.gnd;
  Cyclesim.cycle sim;
  let get name = Bits.to_bstr !(Cyclesim.out_port ~clock_edge:Before sim name) in
  Stdio.printf "busy=%s write_enable=%s\n" (get "busy") (get "we");
  [%expect {| busy=1 write_enable=1111 |}]
;;
