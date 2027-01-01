(** The camera which displays the world that the player walks around in, i.e. the layer named "main".

    Normally it follows the player. Scripts can take control of it using [CameraAcquisition], along with [channel]. *)

val layer : string
(** The name of the layer that this camera displays *)

type data
(** What the camera is aimed at *)

val camera_class : CameraAgent.camera_class
(** The class of this camera *)

val channel : data CameraAcquisition.channel
(** The address for acquiring this camera *)

val look_at : data -> Vec2.t -> unit
(** [look_at data point] aims the camera at [point], in pixels relative to the layer's top-left corner.
    When the camera is displayed, [point] will be as close to the center of the screen
    as it can be without displaying anything outside of the layer. *)

val set_scale : data -> float -> unit
(** [set_scale data scale] makes the camera display everything at [scale] times its actual size *)

val pan_along_path : ?before:Cell.t -> ?after:Cell.t -> speed:float -> string -> BoardInterface.t -> data -> unit
(** [pan_along_path ?before ?after ~speed path_name board data] is a script that smoothly moves the camera along
    the path named [path_name], at a speed of [speed] pixels per second.

    If [before] or [after] is provided, the path is extended to start or end at that cell. *)
