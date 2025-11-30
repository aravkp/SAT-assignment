(* Combined SAT Solver - parser, solver, and main *)

open Printf

(* ========== Parser Section ========== *)

let parse_dimacs filename : int * int list list =
  let clauses = ref [] in
  let num_vars = ref 0 in
  let ic = open_in filename in
  try
    while true do
      let line = input_line ic |> String.trim in
      if line = "" || String.length line = 0 || String.get line 0 = 'c' then
        ()
      else if String.length line > 0 && String.get line 0 = 'p' then
        let parts = String.split_on_char ' ' line |> List.filter ((<>) "") in
        (match parts with
        | _ :: "cnf" :: vars :: _ ->
            num_vars := int_of_string vars
        | _ -> ())
      else
        let parts = String.split_on_char ' ' line |> List.filter ((<>) "") in
        let rec literals acc = function
          | [] -> List.rev acc
          | "0"::_ -> List.rev acc
          | hd::tl ->
              let x = int_of_string hd in
              literals (x::acc) tl
        in
        let lits = literals [] parts in
        if lits <> [] then
          clauses := lits :: !clauses
    done;
    failwith "Shouldn't reach"
  with End_of_file ->
    close_in ic;
    (!num_vars, List.rev !clauses)

let write_solution filename assignment =
  let oc = open_out filename in
  (match assignment with
  | None ->
      output_string oc "UNSAT\n"
  | Some amap ->
      output_string oc "SAT\n";
      amap
      |> List.sort (fun (v1,_) (v2,_) -> compare v1 v2)
      |> List.iter (fun (var, value) ->
          let lit = if value then var else -var in
          fprintf oc "%d " lit
      );
      output_string oc "0\n");
  close_out oc

(* ========== SAT Solver Section ========== *)

type var = int
type value = bool
type dl = int
type clause = (var * bool) list  (* (variable, is_negated) *)
type formula = clause list

type assignment = (var, value * clause option * dl) Hashtbl.t

exception Conflict of clause

(* Status of a clause: "satisfied", "unsatisfied", "unit", "unresolved" *)
let clause_status clause assignments =
  let values =
    List.map (fun (v, neg) ->
      match Hashtbl.find_opt assignments v with
      | None -> None
      | Some (value,_,_) -> Some (if neg then not value else value)
    ) clause
  in
  if List.exists ((=) (Some true)) values then "satisfied"
  else if List.for_all (function Some false -> true | _ -> false) values then "unsatisfied"
  else if (List.length (List.filter ((=) (Some false)) values) = List.length values - 1) then "unit"
  else "unresolved"

let pick_branching_variable variables assignments =
  let unassigned =
    List.find_opt (fun v -> not (Hashtbl.mem assignments v)) variables
  in
  match unassigned with
  | Some v -> (v, true)
  | None -> failwith "No unassigned variables!"

let backtrack assignments b =
  let to_remove =
    Hashtbl.fold (fun var (_,_,dl) acc ->
      if dl > b then var::acc else acc
    ) assignments []
  in
  List.iter (fun var -> Hashtbl.remove assignments var) to_remove

let resolve a b x =
  let tbl = Hashtbl.create 8 in
  List.iter (fun (var,neg) ->
    if var <> x then Hashtbl.replace tbl (var,neg) ()
  ) (a@b);
  Hashtbl.fold (fun (v,n) () acc -> (v,n)::acc) tbl []

let unit_propagation formula_clauses assignments current_dl =
  let finished = ref false in
  while not !finished do
    finished := true;
    List.iter (fun clause ->
      let status = clause_status clause assignments in
      match status with
      | "satisfied" | "unresolved" -> ()
      | "unit" ->
          let unassigned = List.find (fun (v,_) -> not (Hashtbl.mem assignments v)) clause in
          let (v,neg) = unassigned in
          Hashtbl.replace assignments v ((not neg), Some clause, current_dl);
          finished := false
      | _ -> raise (Conflict clause)
    ) formula_clauses
  done

let conflict_analysis clause assignments current_dl =
  if current_dl = 0 then (-1, [])
  else
    let literals = ref (
      List.filter (fun (v,_) ->
        match Hashtbl.find_opt assignments v with
        | Some (_,_,dl) when dl = current_dl -> true
        | _ -> false
      ) clause
    ) in
    let rec loop clause_body =
      if List.length !literals = 1 then clause_body
      else
        let implied = List.filter (fun (v,_) ->
          match Hashtbl.find_opt assignments v with
          | Some (_,Some _,_) -> true
          | _ -> false
        ) !literals in
        if implied = [] then clause_body
        else
          let (v,_) = List.hd implied in
          let antecedent = match Hashtbl.find assignments v with (_,Some ant,_) -> ant | _ -> [] in
          let new_clause = resolve clause_body antecedent v in
          literals := List.filter (fun (v,_) ->
            match Hashtbl.find_opt assignments v with
            | Some (_,_,dl) when dl = current_dl -> true
            | _ -> false
          ) new_clause;
          loop new_clause
    in
    let final_clause = loop clause in
    let decision_levels = List.fold_left (fun acc (v,_) ->
      match Hashtbl.find_opt assignments v with
      | Some (_,_,dl) -> dl :: acc
      | _ -> acc
    ) [] final_clause |> List.sort_uniq compare in
    let backtrack_level =
      if List.length decision_levels <= 1 then 0
      else List.nth decision_levels (List.length decision_levels - 2)
    in
    (backtrack_level, final_clause)

let solve_sat (num_vars:int) (clauses:int list list) : (int * bool) list option =
  let formula_clauses =
    ref (List.map (fun clause -> List.map (fun lit -> (abs lit, lit < 0)) clause) clauses)
  in
  let variables = List.init num_vars (fun i -> i + 1) in
  let assignments : assignment = Hashtbl.create num_vars in
  let current_dl = ref 0 in

  (* Initial unit propagation *)
  let has_conflict = ref false in
  let first_conflict_clause = ref [] in
  (try
     unit_propagation !formula_clauses assignments !current_dl
   with Conflict clause ->
     has_conflict := true; first_conflict_clause := clause);

  if !has_conflict then None
  else
    let rec loop () =
      if Hashtbl.length assignments < List.length variables then begin
        let (v,val_) = pick_branching_variable variables assignments in
        incr current_dl;
        Hashtbl.replace assignments v (val_, None, !current_dl);
        let propagation_conflict = ref false in
        let propagation_conflict_clause = ref [] in
        (try
           unit_propagation !formula_clauses assignments !current_dl
         with Conflict clause ->
           propagation_conflict := true;
           propagation_conflict_clause := clause);
        if not !propagation_conflict then
          loop ()
        else
          let (b, learnt_clause) = conflict_analysis !propagation_conflict_clause assignments !current_dl in
          if b < 0 then None
          else begin
            formula_clauses := !formula_clauses @ [learnt_clause];
            backtrack assignments b;
            current_dl := b;
            loop ()
          end
      end else
        Some (Hashtbl.fold (fun v (value,_,_) acc -> (v, value) :: acc) assignments [])
    in
    loop ()

(* ========== Main Section ========== *)

let () =
  if Array.length Sys.argv <> 3 then (
    print_endline "Usage: ./main <input_file> <output_file>";
    exit 1
  );
  let input_file = Sys.argv.(1) in
  let output_file = Sys.argv.(2) in
  try
    let num_vars, clauses = parse_dimacs input_file in
    Printf.printf "Solving SAT instance with %d variables and %d clauses...\n%!" num_vars (List.length clauses);
    let start_time = Sys.time () in
    let assignment = solve_sat num_vars clauses in
    let end_time = Sys.time () in
    Printf.printf "Solved in %.4f seconds\n%!" (end_time -. start_time);
    write_solution output_file assignment;
    (match assignment with
     | Some _ -> print_endline "SAT - Solution found!"
     | None -> print_endline "UNSAT - No solution exists")
  with e ->
    Printf.printf "Error: %s\n%!" (Printexc.to_string e);
    exit 1

