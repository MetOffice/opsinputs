!-------------------------------------------------------------------------------
! (C) Crown copyright Met Office. All rights reserved.
!-------------------------------------------------------------------------------
! Converts stash code to string.
!-------------------------------------------------------------------------------

elemental function OpsFn_StashNumToName(stashcode)

! Function arguments:
integer, intent(in) :: stashcode

! Function result:
character(len=50)   :: OpsFn_StashNumToName

OpsFn_StashNumToName = "unknown"

select case (stashcode)
  case (1)
    OpsFn_StashNumToName = "pstar"
  case (2)
    OpsFn_StashNumToName = "u"
  case (3)
    OpsFn_StashNumToName = "v"
  case (4)
    OpsFn_StashNumToName = "theta"
  case (10)
    OpsFn_StashNumToName = "q"
  case (12)
    OpsFn_StashNumToName = "qcf"
  case (13)
    OpsFn_StashNumToName = "ConvCloudAmount"
  case (14)
    OpsFn_StashNumToName = "ConvCloudBase"
  case (15)
    OpsFn_StashNumToName = "ConvCloudTop"
  case (23)
    OpsFn_StashNumToName = "SnowAmount"
  case (24)
    OpsFn_StashNumToName = "Tstar"
  case (25)
    OpsFn_StashNumToName = "BLHeight"
  case (30)
    OpsFn_StashNumToName = "ModelSurface"
  case (31)
    OpsFn_StashNumToName = "SeaIce"
  case (33)
    OpsFn_StashNumToName = "orog"
  case (43)
    OpsFn_StashNumToName = "SMCsat"
  case (61)
    OpsFn_StashNumToName = "ozone_old"
  case (90)
    OpsFn_StashNumToName = "aerosol"
  case (101)
    OpsFn_StashNumToName = "SO2_AQ"
  case (150)
    OpsFn_StashNumToName = "w"
  case (151)
    OpsFn_StashNumToName = "p_OD"
  case (152)
    OpsFn_StashNumToName = "rho_OD"
  case (153)
    OpsFn_StashNumToName = "u_OD"
  case (154)
    OpsFn_StashNumToName = "v_OD"
  case (155)
    OpsFn_StashNumToName = "logm_OD"
  case (253)
    OpsFn_StashNumToName = "rho"
  case (254)
    OpsFn_StashNumToName = "qcl"
  case (255)
    OpsFn_StashNumToName = "exner"
  case (259)
    OpsFn_StashNumToName = "ntml"
  case (266)
    OpsFn_StashNumToName = "cloud_bulk"
  case (267)
    OpsFn_StashNumToName = "Cl"
  case (268)
    OpsFn_StashNumToName = "Cf"
  case (272)
    OpsFn_StashNumToName = "qrain"
  case (377)
    OpsFn_StashNumToName = "SnowDensity"
  case (406)
    OpsFn_StashNumToName = "exner_bar"
  case (407)
    OpsFn_StashNumToName = "p"
  case (408)
    OpsFn_StashNumToName = "p_bar"
  case (409)
    OpsFn_StashNumToName = "p_surface"
  case (431)
    OpsFn_StashNumToName = "dust1"
  case (432)
    OpsFn_StashNumToName = "dust2"
  case (433)
    OpsFn_StashNumToName = "dust3"
  case (434)
    OpsFn_StashNumToName = "dust4"
  case (435)
    OpsFn_StashNumToName = "dust5"
  case (436)
    OpsFn_StashNumToName = "dust6"
  case (450)
    OpsFn_StashNumToName = "Gp"
  case (451)
    OpsFn_StashNumToName = "rhoY"
  case (452)
    OpsFn_StashNumToName = "rhoY_bar"
  case (453)
    OpsFn_StashNumToName = "rho_bar"
  case (454)
    OpsFn_StashNumToName = "Hexner"
  case (455)
    OpsFn_StashNumToName = "q_bar"
  case (456)
    OpsFn_StashNumToName = "qc"
  case (457)
    OpsFn_StashNumToName = "rh"
  case (458)
    OpsFn_StashNumToName = "Iw"
  case (459)
    OpsFn_StashNumToName = "Vtheta"
  case (460)
    OpsFn_StashNumToName = "Vtheta_bar"
  case (461)
    OpsFn_StashNumToName = "logm"
  case (462)
    OpsFn_StashNumToName = "r_p"
  case (463)
    OpsFn_StashNumToName = "r_theta"
  case (464)
    OpsFn_StashNumToName = "r_psi"
  case (465)
    OpsFn_StashNumToName = "r_u"
  case (466)
    OpsFn_StashNumToName = "r_v"
  case (467)
    OpsFn_StashNumToName = "r_u_theta"
  case (468)
    OpsFn_StashNumToName = "r_v_theta"
  case (469)
    OpsFn_StashNumToName = "Aw"
  case (470)
    OpsFn_StashNumToName = "BLcoeff1"
  case (471)
    OpsFn_StashNumToName = "BLcoeff2"
  case (472)
    OpsFn_StashNumToName = "TauX"
  case (473)
    OpsFn_StashNumToName = "TauY"
  case (474)
    OpsFn_StashNumToName = "Hp"
  case (475)
    OpsFn_StashNumToName = "RHtotal"
  case (476)
    OpsFn_StashNumToName = "pstar_tend"
  case (477)
    OpsFn_StashNumToName = "div_tend"
  case (478)
    OpsFn_StashNumToName = "PV"
  case (480)
    OpsFn_StashNumToName = "ozone_new"
  case (500)
    OpsFn_StashNumToName = "psi"
  case (501)
    OpsFn_StashNumToName = "chi"
  case (502)
    OpsFn_StashNumToName = "Ap"
  case (503)
    OpsFn_StashNumToName = "mu"
  case (504)
    OpsFn_StashNumToName = "alpha"
  case (505)
    OpsFn_StashNumToName = "qT_bar"
  case (506)
    OpsFn_StashNumToName = "BCcoeffs"
  case (509)
    OpsFn_StashNumToName = "psi_BL"
  case (510)
    OpsFn_StashNumToName = "chi_BL"
  case (511)
    OpsFn_StashNumToName = "Ap_BL"
  case (512)
    OpsFn_StashNumToName = "psi_bal"
  case (513)
    OpsFn_StashNumToName = "chi_bal"
  case (514)
    OpsFn_StashNumToName = "psi_b"
  case (515)
    OpsFn_StashNumToName = "psi_ub"
  case (600)
    OpsFn_StashNumToName = "u_div"
  case (601)
    OpsFn_StashNumToName = "v_div"
  case (602)
    OpsFn_StashNumToName = "u_nondiv"
  case (603)
    OpsFn_StashNumToName = "v_nondiv"
  case (604)
    OpsFn_StashNumToName = "vort"
  case (605)
    OpsFn_StashNumToName = "div"
  case (606)
    OpsFn_StashNumToName = "PE_A"
  case (607)
    OpsFn_StashNumToName = "PE_E"
  case (608)
    OpsFn_StashNumToName = "KE_tot"
  case (609)
    OpsFn_StashNumToName = "KE_div"
  case (610)
    OpsFn_StashNumToName = "KE_nondiv"
  case (611)
    OpsFn_StashNumToName = "E_tot"
  case (612)
    OpsFn_StashNumToName = "WtChiSq"
  case (1235)
    OpsFn_StashNumToName = "SWradiation"
  case (2285)
    OpsFn_StashNumToName = "AODClim"
  case (2298)
    OpsFn_StashNumToName = "TotalAOD"
  case (2422)
    OpsFn_StashNumToName = "AOD"
  case (3208)
    OpsFn_StashNumToName = "RichNumber"
  case (3209)
    OpsFn_StashNumToName = "u10"
  case (3210)
    OpsFn_StashNumToName = "v10"
  case (3225)
    OpsFn_StashNumToName = "u10_B_grid"
  case (3226)
    OpsFn_StashNumToName = "v10_B_grid"
  case (3236)
    OpsFn_StashNumToName = "t2"
  case (3245)
    OpsFn_StashNumToName = "rh2"
  case (3247)
    OpsFn_StashNumToName = "vis"
  case (3255)
    OpsFn_StashNumToName = "qt2"
  case (3464)
    OpsFn_StashNumToName = "ObukhovLength"
  case (3465)
    OpsFn_StashNumToName = "FrictionVel"
  case (3476)
    OpsFn_StashNumToName = "BLtype"
  case (4203)
    OpsFn_StashNumToName = "SurfRainRate_LS"
  case (4204)
    OpsFn_StashNumToName = "SurfSnowRate_LS"
  case (4205)
    OpsFn_StashNumToName = "ql_layer"
  case (4206)
    OpsFn_StashNumToName = "qf_layer"
  case (4207)
    OpsFn_StashNumToName = "rh"
  case (4210)
    OpsFn_StashNumToName = "CDNC"
  case (4222)
    OpsFn_StashNumToName = "RainRate_layer"
  case (5185)
    OpsFn_StashNumToName = "u_conv"
  case (5186)
    OpsFn_StashNumToName = "v_conv"
  case (5187)
    OpsFn_StashNumToName = "th_conv"
  case (5188)
    OpsFn_StashNumToName = "q_conv"
  case (5205)
    OpsFn_StashNumToName = "SurfRainRate_conv"
  case (5206)
    OpsFn_StashNumToName = "SurfSnowRate_conv"
  case (5212)
    OpsFn_StashNumToName = "cloud_conv"
  case (5213)
    OpsFn_StashNumToName = "qc_conv"
  case (5226)
    OpsFn_StashNumToName = "PrecipAcc6hr"
  case (5246)
    OpsFn_StashNumToName = "mflx_A"
  case (5247)
    OpsFn_StashNumToName = "mflx_I"
  case (5248)
    OpsFn_StashNumToName = "mflx"
  case (5250)
    OpsFn_StashNumToName = "up_mflx"
  case (5270)
    OpsFn_StashNumToName = "shallowc"
  case (5295)
    OpsFn_StashNumToName = "mflx_sub"
  case (6001)
    OpsFn_StashNumToName = "WAVE_HGHT"
  case (6017)
    OpsFn_StashNumToName = "WIND_SPED"
  case (8223)
    OpsFn_StashNumToName = "SoilMoisture"
  case (8225)
    OpsFn_StashNumToName = "SoilTemp"
  case (9201)
    OpsFn_StashNumToName = "cloud_layer"
  case (9203)
    OpsFn_StashNumToName = "LowCloudAmount"
  case (9204)
    OpsFn_StashNumToName = "MedCloudAmount"
  case (9210)
    OpsFn_StashNumToName = "2p5CloudBase"
  case (9217)
    OpsFn_StashNumToName = "CloudAmount"
  case (9219)
    OpsFn_StashNumToName = "LowCloudBase"
  case (9229)
    OpsFn_StashNumToName = "RH_AfterMainCloud"
  case (9999)
    OpsFn_StashNumToName = "theta2"
  case (15201)
    OpsFn_StashNumToName = "u_p_B_grid"
  case (16004)
    OpsFn_StashNumToName = "T"
  case (16203)
    OpsFn_StashNumToName = "t_p"
  case (16204)
    OpsFn_StashNumToName = "rh_p"
  case (16207)
    OpsFn_StashNumToName = "qT"
  case (16222)
    OpsFn_StashNumToName = "pmsl"
  case (16226)
    OpsFn_StashNumToName = "ozone_p"
  case (17220)
    OpsFn_StashNumToName = "PM10_AQ"
  case (17221)
    OpsFn_StashNumToName = "PM2p5_AQ"
  case (17257)
    OpsFn_StashNumToName = "dustt"
  case (18001)
    OpsFn_StashNumToName = "qT_old"
  case (20000)
    OpsFn_StashNumToName = "PSurfParamA"
  case (20001)
    OpsFn_StashNumToName = "PSurfParamB"
  case (20002)
    OpsFn_StashNumToName = "LapseRate"
  case (34001)
    OpsFn_StashNumToName = "O3_AQ"
  case (34004)
    OpsFn_StashNumToName = "NO2_AQ"
  case (34010)
    OpsFn_StashNumToName = "CO_AQ"
  case (44011)
    OpsFn_StashNumToName = "CoastDist"
  case (44012)
    OpsFn_StashNumToName = "MWEmissAtlas"
  case (44013)
    OpsFn_StashNumToName = "MWEmErrAtlas"
  case (80000)
    OpsFn_StashNumToName = "theta_unslanted"
  case (80001)
    OpsFn_StashNumToName = "u_unslanted"
  case (80002)
    OpsFn_StashNumToName = "v_unslanted"
  case (80003)
    OpsFn_StashNumToName = "q_unslanted"
  case (80004)
    OpsFn_StashNumToName = "p_unslanted"
  case (999998)
    OpsFn_StashNumToName = "cha"
  case (999999)
    OpsFn_StashNumToName = "mss"
end select

end function OpsFn_StashNumToName
