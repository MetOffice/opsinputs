! (C) Crown Copyright 2026 Met Office. All rights reserved.
!

program test_fill_varnames_with_channels
use, intrinsic :: iso_c_binding, only: c_int
use opsinputs_fill_mod, only: opsinputs_fill_varnames_with_channels
use opsinputs_utils_mod, only: max_varname_with_channel_length
implicit none

integer(c_int), parameter :: channels(3) = [3_c_int, 7_c_int, 11_c_int]
integer(c_int), parameter :: no_channels(0) = [integer(c_int) ::]
character(len=max_varname_with_channel_length), parameter :: suffixed_names(3) = &
  [character(len=max_varname_with_channel_length) :: "pressure_3", "pressure_7", "pressure_11"]
character(len=max_varname_with_channel_length), allocatable :: names(:)

names = opsinputs_fill_varnames_with_channels("pressure", channels, JediVarHasChannels=.false.)
if (size(names) /= size(channels)) error stop "Unsuffixed names: expected one name per channel"
if (.not. all(names == "pressure")) error stop "Unsuffixed names: expected pressure for every channel"

names = opsinputs_fill_varnames_with_channels("pressure", channels)
if (size(names) /= size(channels)) error stop "Default names: expected one name per channel"
if (.not. all(names == suffixed_names)) error stop "Default names: incorrect channel suffixes"

names = opsinputs_fill_varnames_with_channels("pressure", channels, JediVarHasChannels=.true.)
if (size(names) /= size(channels)) error stop "Suffixed names: expected one name per channel"
if (.not. all(names == suffixed_names)) error stop "Suffixed names: incorrect channel suffixes"

names = opsinputs_fill_varnames_with_channels("pressure", no_channels)
if (size(names) /= 1) error stop "Empty channels, default: expected a single name"
if (names(1) /= "pressure") error stop "Empty channels, default: expected pressure"

names = opsinputs_fill_varnames_with_channels("pressure", no_channels, JediVarHasChannels=.true.)
if (size(names) /= 1) error stop "Empty channels, true: expected a single name"
if (names(1) /= "pressure") error stop "Empty channels, true: expected pressure"

names = opsinputs_fill_varnames_with_channels("pressure", no_channels, JediVarHasChannels=.false.)
if (size(names) /= 1) error stop "Empty channels, false: expected a single name"
if (names(1) /= "pressure") error stop "Empty channels, false: expected pressure"

end program test_fill_varnames_with_channels
