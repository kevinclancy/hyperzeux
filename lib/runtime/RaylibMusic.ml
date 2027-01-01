(** Plays music files using raylib. Supports the WAV, OGG, MP3, QOA, XM, and MOD formats. *)

type song = Raylib.Music.t

let start (filename : string) : song option =
  if not (Sys.file_exists filename) then None
  else begin
    if not (Raylib.is_audio_device_ready ()) then Raylib.init_audio_device ();
    let song = Raylib.load_music_stream filename in
    Raylib.play_music_stream song;
    if Raylib.is_music_stream_playing song then Some song
    else begin
      Raylib.unload_music_stream song;
      None
    end
  end

let update : song -> unit = Raylib.update_music_stream

let set_volume : song -> float -> unit = Raylib.set_music_volume

let stop (song : song) : unit =
  Raylib.stop_music_stream song;
  Raylib.unload_music_stream song
