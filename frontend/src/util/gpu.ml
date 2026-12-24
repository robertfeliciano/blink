type backends = Cuda | Hip | Cuda_and_hip
type execution_space = Host | Device of Range.t | Global of Range.t
type buffer_transfer = Upload | Download | Upload_and_download
type 'a storage = Initialized of 'a | Block_shared

let is_device_code = function Host -> false | Device _ | Global _ -> true

type annotation = Device_annotation | Global_annotation

let annotation = function
  | "device" -> Some Device_annotation
  | "global" -> Some Global_annotation
  | _ -> None

type coordinate =
  | Thread_index
  | Block_index
  | Block_dimensions
  | Grid_dimensions

type axis = X | Y | Z
type variable = Coordinates of coordinate | Subgroup_width
type builtin = Component of coordinate * axis | Warp_size

let coordinate_names =
  [
    (Thread_index, "threadIdx");
    (Block_index, "blockIdx");
    (Block_dimensions, "blockDim");
    (Grid_dimensions, "gridDim");
  ]

let warp_size_name = "warpSize"
let sync_name = "sync"

let variable name =
  if name = warp_size_name then Some Subgroup_width
  else
    List.find_map
      (fun (coordinate, spelling) ->
        if name = spelling then Some (Coordinates coordinate) else None)
      coordinate_names

let axis = function "x" -> Some X | "y" -> Some Y | "z" -> Some Z | _ -> None

let builtin_name = function
  | Warp_size -> warp_size_name
  | Component (coordinate, axis) -> (
      List.assoc coordinate coordinate_names
      ^ "."
      ^ match axis with X -> "x" | Y -> "y" | Z -> "z")
