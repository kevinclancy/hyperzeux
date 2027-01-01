(** Everything needed to make a game.

    A game is made out of bundles of content (see [Bundle]), which are passed to [App.edit] in order to design
    boards for it, and to [App.play] once it's finished. For example:

    {[
      open Hyperzeux

      let villager : Agent.agent_class =
        BumpBot.create "villager" (Still "villager.png") Color.yellow (fun context _ ->
          Speech.say_as context [ "Hello!" ];
          Speech.close context.board
        )

      let my_game : Bundle.t =
        { (Bundle.empty "my_game") with agent_classes = [ villager ] }

      let () = App.edit [ global_bundle ; my_game ]
    ]} *)

(** {1 Running games} *)

module App = Hyperzeux_runtime.App
module Bundle = Hyperzeux_core.Bundle

let global_bundle : Bundle.t =
  (** Content that most games include: the player, cameras, a music player, and basic scenery *)
  Hyperzeux_kit.GlobalBundle.create (module Hyperzeux_runtime.RaylibMusic)

(** {1 Agents}

    Each kind of agent has a module describing what its states can respond to. All of them are instances of [StateMachine]. *)

module StateMachine = Hyperzeux_core.StateMachine
module Agent = Hyperzeux_core.Agent
module AmbientAgent = Hyperzeux_core.AmbientAgent
module RegionAgent = Hyperzeux_core.RegionAgent
module CameraAgent = Hyperzeux_core.CameraAgent

(** {1 What scripts can do} *)

module Script = Hyperzeux_core.Script
module Action = Hyperzeux_core.Action
module BoardInterface = Hyperzeux_core.BoardInterface
module Puppet = Hyperzeux_core.Puppet
module PuppetExternal = Hyperzeux_core.PuppetExternal
module Channel = Hyperzeux_core.Channel
module Reply = Hyperzeux_core.Reply

(** {1 Ready-made agents and scripts} *)

module Walking = Hyperzeux_kit.Walking
module Speech = Hyperzeux_kit.Speech
module Music = Hyperzeux_kit.Music
module BumpBot = Hyperzeux_kit.BumpBot
module Trigger = Hyperzeux_kit.Trigger
module AgentAcquisition = Hyperzeux_kit.AgentAcquisition
module CameraAcquisition = Hyperzeux_kit.CameraAcquisition
module Acquisition = Hyperzeux_kit.Acquisition
module Invariants = Hyperzeux_kit.Invariants
module Player = Hyperzeux_kit.Player
module WorldCamera = Hyperzeux_kit.WorldCamera
module SpeechCamera = Hyperzeux_kit.SpeechCamera
module GlobalBundle = Hyperzeux_kit.GlobalBundle
module MusicPlayer = Hyperzeux_kit.MusicPlayer

(** {1 Scenery and appearance} *)

module StaticObject = Hyperzeux_core.StaticObject
module LineStyle = Hyperzeux_core.LineStyle
module AsciiFont = Hyperzeux_core.AsciiFont
module Sprite = Hyperzeux_core.Sprite
module Color = Hyperzeux_core.Color

(** {1 Vocabulary} *)

module Common = Hyperzeux_core.Common
module Config = Hyperzeux_core.Config
module Direction = Hyperzeux_core.Direction
module Cell = Hyperzeux_core.Cell
module Position = Hyperzeux_core.Position
module Vec2 = Hyperzeux_core.Vec2
module Region = Hyperzeux_core.Region
module Path = Hyperzeux_core.Path
module Curve = Hyperzeux_core.Curve
module Key = Hyperzeux_core.Key

(** {1 Boards}

    Useful for creating boards using code rather than the editor, and for testing games without opening a window. *)

module TileGrid = Hyperzeux_core.TileGrid
module Blueprint = Hyperzeux_core.Blueprint
module BoardFile = Hyperzeux_core.BoardFile
module Catalog = Hyperzeux_core.Catalog
module Board = Hyperzeux_core.Board
