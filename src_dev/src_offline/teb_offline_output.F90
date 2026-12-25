!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      09/2026 -- mvarentsov
!!        Write external-emulator and interval-mean runoff diagnostics.
!!      11/2026 -- mvarentsov
!!        Share per-cell CSV and metadata, retaining interval state on restart.
!!        Include configured layer counts and depths in parameter metadata.
!!        Report the named wind scheme in the parameter metadata.
!!        Include the dynamic roughness and displacement settings.
!!      12/2026 -- mvarentsov
!!        Report layer thickness for the original cell in both tables.
!!        Record the resolved thermal profiles under their original cell IDs.
!!        Report nominal road, roof and snow roughness by column.
!!        Report heat roughness selectors alongside vegetation ratios.
!!        Share CSV formatting while keeping emulator and runoff files local.
!!        Report material profiles directly from both input blocks.
!!        Use the main CSV cell selection for the two auxiliary streams.
!!        Report original building inputs even after a restart.
!!        Timestamp offline streams from the shared forcing clock.
!!        Omit garden emulator fields when the garden is disabled.
!-------------------------------------------------------------------------------
MODULE TEB_OFFLINE_OUTPUT
USE sfc_teb, ONLY: TEB_OPTIONS_t, BEM_OPTIONS_t
USE MODD_TEB_OPTION_n, ONLY: TEB_EXTERNAL_SURFACE
USE TEB_OFFLINE_HOST, ONLY: TEB_BLOCK, BLOCK_CONFIG, active
USE TEB_CSV, ONLY: CSV_ADD, CSV_TIMESTAMP, CSV_MATERIAL_HEADER, WRITE_MATERIAL_PROFILE
IMPLICIT NONE
PRIVATE
PUBLIC :: OUTPUT_FILES, OPEN_OFFLINE_OUTPUT, WRITE_OFFLINE_OUTPUT, CLOSE_OFFLINE_OUTPUT, WRITE_METADATA
TYPE OUTPUT_FILES
  INTEGER,ALLOCATABLE::emu(:,:),runoff(:,:)
  LOGICAL,ALLOCATABLE::emu_header(:,:),runoff_header(:,:)
END TYPE
CONTAINS
FUNCTION point_path(prefix,kind,b,id,single) RESULT(path)
CHARACTER(LEN=*),INTENT(IN)::prefix,kind
INTEGER,INTENT(IN)::b,id
LOGICAL,INTENT(IN)::single
CHARACTER(LEN=:),ALLOCATABLE::path
CHARACTER(LEN=32)::cb,ci
WRITE(cb,'(I0)') b
WRITE(ci,'(I0)') id
path=prefix//'TEB_'//kind
IF(.NOT.single) path=path//'_b'//TRIM(cb)//'_c'//TRIM(ci)
path=path//'.csv'
END FUNCTION

SUBROUTINE OPEN_OFFLINE_OUTPUT(prefix,cfg,n,log_blocks,log_cells,files)
! Retain the block's original dimensions for filenames and stable ID lookup.
CHARACTER(LEN=*), INTENT(IN)   :: prefix        ! Output directory with trailing separator
TYPE(BLOCK_CONFIG), INTENT(IN) :: cfg           ! Independent emulator and runoff switches
INTEGER, INTENT(IN)            :: n             ! Largest stable cell ID
INTEGER, INTENT(IN)            :: log_blocks(:) ! Selected blocks
INTEGER, INTENT(IN)            :: log_cells(:)  ! Corresponding stable cell IDs
TYPE(OUTPUT_FILES), INTENT(OUT):: files         ! File units and header flags indexed by ID,block
INTEGER                        :: b             ! Current block
INTEGER                        :: j             ! Pair index
INTEGER                        :: id            ! Stable cell ID
INTEGER                        :: rc            ! File open status
CHARACTER(LEN=:),ALLOCATABLE::path
LOGICAL::single
ALLOCATE(files%emu(n,cfg%nblocks),files%runoff(n,cfg%nblocks))
ALLOCATE(files%emu_header(n,cfg%nblocks),files%runoff_header(n,cfg%nblocks))
files%emu=0
files%runoff=0
files%emu_header=.FALSE.
files%runoff_header=.FALSE.
single=cfg%nvec==1 .AND. cfg%nblocks==1
DO j=1,SIZE(log_cells)
  b=log_blocks(j)
  id=log_cells(j)
  IF(cfg%write_emu) THEN
    path=point_path(prefix,'emu',b,id,single)
    OPEN(NEWUNIT=files%emu(id,b),FILE=path,STATUS='REPLACE',ACTION='WRITE',IOSTAT=rc)
    IF(rc/=0) THEN
      WRITE(*,*) 'Cannot create ',path
      ERROR STOP 'Offline emulator output failed'
    END IF
  END IF
  IF(cfg%write_runoff) THEN
    path=point_path(prefix,'runoff',b,id,single)
    OPEN(NEWUNIT=files%runoff(id,b),FILE=path,STATUS='REPLACE',ACTION='WRITE',IOSTAT=rc)
    IF(rc/=0) THEN
      WRITE(*,*) 'Cannot create ',path
      ERROR STOP 'Offline runoff output failed'
    END IF
  END IF
END DO
END SUBROUTINE

SUBROUTINE WRITE_OFFLINE_OUTPUT(c,ids,cadence,files,topts)
TYPE(TEB_OPTIONS_t),INTENT(IN)::topts
TYPE(TEB_BLOCK),INTENT(INOUT)::c
INTEGER,INTENT(IN)::ids(:),cadence
TYPE(OUTPUT_FILES),INTENT(INOUT)::files
CHARACTER(LEN=4096)::emu_hdr,emu_line,runoff_hdr,runoff_line
CHARACTER(LEN=19) :: time_buf  ! UTC end of the current output interval
CHARACTER(LEN=24)::emu_names(64),runoff_names(8)
INTEGER::j,b,id,emu_ncol,runoff_ncol,rc
DO j=1,c%nvec
  IF(.NOT.active(c,j)) CYCLE
  c%runoff_road_acc(j)=c%runoff_road_acc(j)+c%teb_runoff_road(j)
  c%runoff_roof_acc(j)=c%runoff_roof_acc(j)+c%teb_runoff_roof(j)
END DO
c%output_count=c%output_count+1
IF(MOD(c%ntstep+1,cadence)/=0) RETURN
ASSOCIATE (clock => c%FORC_IN%TTIME)
  time_buf = CSV_TIMESTAMP(clock%TDATE%YEAR, clock%TDATE%MONTH, clock%TDATE%DAY, clock%TIME)
END ASSOCIATE
b=c%iblock
DO j=1,c%nvec
  IF(.NOT.active(c,j)) CYCLE
  id=ids(j)
  IF (files%emu(id,b)==0 .AND. files%runoff(id,b)==0) CYCLE
  emu_ncol=0
  emu_hdr='time'
  emu_line=time_buf
  IF (TEB_EXTERNAL_SURFACE(topts%LGARDEN, topts%CTYPE_GARDEN)) THEN
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_TAU',c%emu_tau(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_CD_EFF',c%emu_cd_eff(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_CH_EFF',c%emu_ch_eff(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_CH_NAIVE',c%emu_ch_naive(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_V',c%emu_v_star(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_T',c%emu_t_star(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_Q',c%emu_q_star(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_CA_CAN',c%emu_ca_can(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_CA_EFF',c%emu_ca_eff(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_TS',c%emu_ts(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_H',c%emu_h(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_LE',c%emu_le(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_EVAP',c%emu_evap(j))
  END IF
  IF (TEB_EXTERNAL_SURFACE(topts%LGREENROOF, topts%CTYPE_GREENROOF)) THEN
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_CD',c%emu_gr_cd(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_CH',c%emu_gr_ch(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_CA',c%emu_gr_ca(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_V',c%emu_gr_v(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_T',c%emu_gr_t(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_Q',c%emu_gr_q(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_PSW',c%emu_gr_psw(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_PLW',c%emu_gr_plw(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_TS',c%emu_gr_ts(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_RN',c%emu_gr_rn(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_H',c%emu_gr_h(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_LE',c%emu_gr_le(j))
    CALL CSV_ADD(emu_hdr,emu_line,emu_ncol,emu_names,'EMU_GR_EVAP',c%emu_gr_evap(j))
  END IF
  IF(files%emu(id,b)/=0 .AND. emu_ncol>0) THEN
    IF(.NOT.files%emu_header(id,b)) THEN
      WRITE(files%emu(id,b),'(A)',IOSTAT=rc) TRIM(emu_hdr)
      CALL check_write(rc)
      files%emu_header(id,b)=.TRUE.
    END IF
    WRITE(files%emu(id,b),'(A)',IOSTAT=rc) TRIM(emu_line)
    CALL check_write(rc)
  END IF
  IF(files%runoff(id,b)/=0) THEN
    runoff_ncol=0
    runoff_hdr='time'
    runoff_line=time_buf
    CALL CSV_ADD(runoff_hdr,runoff_line,runoff_ncol,runoff_names,'RUNOFF_ROAD', &
                 c%runoff_road_acc(j)/c%output_count)
    CALL CSV_ADD(runoff_hdr,runoff_line,runoff_ncol,runoff_names,'RUNOFF_ROOF', &
                 c%runoff_roof_acc(j)/c%output_count)
    IF(.NOT.files%runoff_header(id,b)) THEN
      WRITE(files%runoff(id,b),'(A)',IOSTAT=rc) TRIM(runoff_hdr)
      CALL check_write(rc)
      files%runoff_header(id,b)=.TRUE.
    END IF
    WRITE(files%runoff(id,b),'(A)',IOSTAT=rc) TRIM(runoff_line)
    CALL check_write(rc)
  END IF
END DO
c%runoff_road_acc=0.
c%runoff_roof_acc=0.
c%output_count=0
END SUBROUTINE

SUBROUTINE check_write(rc)
INTEGER,INTENT(IN)::rc
IF(rc/=0) ERROR STOP 'Offline CSV write failed'
END SUBROUTINE

SUBROUTINE CLOSE_OFFLINE_OUTPUT(files)
TYPE(OUTPUT_FILES),INTENT(INOUT)::files
INTEGER::b,j,rc
DO b=1,SIZE(files%emu,2)
  DO j=1,SIZE(files%emu,1)
    IF(files%emu(j,b)/=0) THEN
      CLOSE(files%emu(j,b),IOSTAT=rc)
      CALL check_write(rc)
    END IF
    IF(files%runoff(j,b)/=0) THEN
      CLOSE(files%runoff(j,b),IOSTAT=rc)
      CALL check_write(rc)
    END IF
  END DO
END DO
END SUBROUTINE

SUBROUTINE WRITE_METADATA(prefix,cfg,blocks,ids,topts,bopts,z0h_specs,town_specs)
CHARACTER(LEN=*),INTENT(IN)::prefix
TYPE(BLOCK_CONFIG),INTENT(IN)::cfg
TYPE(TEB_BLOCK),INTENT(IN)::blocks(:)
INTEGER,INTENT(IN)::ids(:,:)
TYPE(TEB_OPTIONS_t),INTENT(IN)::topts
TYPE(BEM_OPTIONS_t),INTENT(IN)::bopts
CHARACTER(LEN=*),INTENT(IN)::z0h_specs(5),town_specs(2)
INTEGER::unit,rc,b,j,k
OPEN(NEWUNIT=unit,FILE=prefix//'cells.csv',STATUS='REPLACE',ACTION='WRITE',IOSTAT=rc)
CALL check_write(rc)
WRITE(unit,'(A)') 'block;cell;position;active'
DO b=1,SIZE(blocks)
  DO j=1,blocks(b)%nvec
    WRITE(unit,'(I0,A,I0,A,I0,A,L1)') b,';',ids(j,b),';',j,';',active(blocks(b),j)
  END DO
END DO
CLOSE(unit)
OPEN(NEWUNIT=unit,FILE=prefix//'parameters.csv',STATUS='REPLACE',ACTION='WRITE',IOSTAT=rc)
CALL check_write(rc)
WRITE(unit,'(A)') 'block;cell;parameter;value'
DO b=1,SIZE(blocks)
  DO j=1,blocks(b)%nvec
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';dt;',blocks(b)%dt
    WRITE(unit,'(I0,A,I0,A,I0)') b,';',ids(j,b),';teb_nroof_layer;',topts%NROOF_LAYER
    WRITE(unit,'(I0,A,I0,A,I0)') b,';',ids(j,b),';teb_nroad_layer;',topts%NROAD_LAYER
    WRITE(unit,'(I0,A,I0,A,I0)') b,';',ids(j,b),';teb_nwall_layer;',topts%NWALL_LAYER
    DO k=1,topts%NROOF_LAYER
      WRITE(unit,'(I0,A,I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_d_rf[',k,'];',blocks(b)%TPARAMS%XD_ROOF(j,k)
    END DO
    DO k=1,topts%NROAD_LAYER
      WRITE(unit,'(I0,A,I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_d_rd[',k,'];',blocks(b)%TPARAMS%XD_ROAD(j,k)
    END DO
    DO k=1,topts%NWALL_LAYER
      WRITE(unit,'(I0,A,I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_d_wl[',k,'];',blocks(b)%TPARAMS%XD_WALL(j,k)
    END DO
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_h_bld;',blocks(b)%TPARAMS%XBLD_HEIGHT(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_fr_bld;',blocks(b)%TPARAMS%XBLD(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';fr_garden;',blocks(b)%TPARAMS%XGARDEN(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_h2w;',blocks(b)%TPARAMS%XCAN_HW_RATIO(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_road_dir;',blocks(b)%TPARAMS%XROAD_DIR(j)
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_hroad_dir;',topts%CROAD_DIR
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_wall_opt;',topts%CWALL_OPT
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_ti_bld_init;',blocks(b)%BPARAMS%XTI_BLD_INIT(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_qi_bld_init;',blocks(b)%BPARAMS%XQI_BLD_INIT(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_alb_rf_so;',blocks(b)%TPARAMS%XALB_ROOF(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_alb_rf_th;',blocks(b)%urb_alb_rf_th(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_emis_rf;',blocks(b)%TPARAMS%XEMIS_ROOF(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_z0_rf;',blocks(b)%TPARAMS%XZ0_ROOF(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_hcap_rf;',blocks(b)%TPARAMS%XHC_ROOF(j,1)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_hcon_rf;',blocks(b)%TPARAMS%XTC_ROOF(j,1)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_alb_rd_so;',blocks(b)%TPARAMS%XALB_ROAD(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_alb_rd_th;',blocks(b)%urb_alb_rd_th(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_emis_rd;',blocks(b)%TPARAMS%XEMIS_ROAD(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_z0_rd;',blocks(b)%TPARAMS%XZ0_ROAD(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_hcap_rd;',blocks(b)%TPARAMS%XHC_ROAD(j,1)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_hcon_rd;',blocks(b)%TPARAMS%XTC_ROAD(j,1)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_alb_wl_so;',blocks(b)%TPARAMS%XALB_WALL(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_alb_wl_th;',blocks(b)%urb_alb_wl_th(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_emis_wl;',blocks(b)%TPARAMS%XEMIS_WALL(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_hcap_wl;',blocks(b)%TPARAMS%XHC_WALL(j,1)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_hcon_wl;',blocks(b)%TPARAMS%XTC_WALL(j,1)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_z0_snow;',blocks(b)%TPARAMS%XZ0_SNOW(j)
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_itype_bem;',topts%CBEM
    WRITE(unit,'(I0,A,I0,A,L1)') b,';',ids(j,b),';teb_lbem_ac;',bopts%LBEM_AC
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_itype_natvent;',bopts%CNATVENT
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_itype_bem_cool;',bopts%CCOOL_COIL
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_itype_bem_heat;',bopts%CHEAT_COIL
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_frac_gz;',blocks(b)%BPARAMS%XGR(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_tcool_target;',blocks(b)%BPARAMS%XTCOOL_TARGET(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_theat_target;',blocks(b)%BPARAMS%XTHEAT_TARGET(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_zresidential;',blocks(b)%TPARAMS%XRESIDENTIAL(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_dt_res;',blocks(b)%TPARAMS%XDT_RES(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_dt_off;',blocks(b)%TPARAMS%XDT_OFF(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_bem_inf;',blocks(b)%BPARAMS%XINF(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_bem_vent;',blocks(b)%BPARAMS%XV_VENT(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_bem_cop;',blocks(b)%BPARAMS%XCOP_RAT(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_cap_sys_rat;',blocks(b)%BPARAMS%XCAP_SYS_RAT_INIT(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_m_sys_rat;',blocks(b)%BPARAMS%XM_SYS_RAT_INIT(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_cap_sys_heat;',blocks(b)%BPARAMS%XCAP_SYS_HEAT(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';ahf_traffic;',blocks(b)%TPARAMS%XH_TRAFFIC_MEAN(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';ahf_industry;',blocks(b)%TPARAMS%XH_INDUSTRY(j)
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_ctype_wind;',TRIM(topts%CTYPE_WIND)
    DO k=1,8
      WRITE(unit,'(I0,A,I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_fai_',k,';',blocks(b)%TPARAMS%XFAI(j,k)
    END DO
    WRITE(unit,'(I0,A,I0,A,L1)') b,';',ids(j,b),';teb_lgarden;',topts%LGARDEN
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_type_garden;',topts%CTYPE_GARDEN
    ! Keep both historical ratio rows as emulator diagnostics. The
    ! teb_ctype_z0_o_z0h_* rows below record the actual source rules.
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_z0_gdn;',blocks(b)%TPARAMS%XZ0_GD(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_z0_o_z0h_gdn;',blocks(b)%teb_z0_o_z0h_gd(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_alb_gdn;',blocks(b)%TPARAMS%XALB_GD(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_emis_gdn;',blocks(b)%TPARAMS%XEMIS_GD(j)
    WRITE(unit,'(I0,A,I0,A,L1)') b,';',ids(j,b),';teb_lgreenroof;',topts%LGREENROOF
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_type_greenroof;',topts%CTYPE_GREENROOF
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_frac_gr;',blocks(b)%TPARAMS%XGREENROOF(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_z0_grf;',blocks(b)%TPARAMS%XZ0_GR(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_z0_o_z0h_grf;',blocks(b)%teb_z0_o_z0h_gr(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_alb_grf;',blocks(b)%TPARAMS%XALB_GR(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';urb_emis_grf;',blocks(b)%TPARAMS%XEMIS_GR(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';proxy_phu_gdn;',blocks(b)%TPARAMS%XPROXY_PHU_GDN
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';proxy_phu_grf;',blocks(b)%TPARAMS%XPROXY_PHU_GRF
    WRITE(unit,'(I0,A,I0,A,L1)') b,';',ids(j,b),';teb_lsolar_panel;',topts%LSOLAR_PANEL
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_fr_panel;',blocks(b)%TPARAMS%XFRAC_PANEL(j)
    WRITE(unit,'(I0,A,I0,A,L1)') b,';',ids(j,b),';teb_lroad_irrig;',topts%LROAD_IRRIG
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_rd_irrig_start_m;', &
      blocks(b)%TPARAMS%XRD_START_MONTH(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_rd_irrig_end_m;',blocks(b)%TPARAMS%XRD_END_MONTH(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_rd_irrig_start_h;', &
      blocks(b)%TPARAMS%XRD_START_HOUR(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_rd_irrig_end_h;',blocks(b)%TPARAMS%XRD_END_HOUR(j)
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_rd_irrig_sum;',blocks(b)%TPARAMS%XRD_24H_IRRIG(j)
    WRITE(unit,'(I0,A,I0,A,I0)') b,';',ids(j,b),';teb_utc_hour;',blocks(b)%TPARAMS%NUTC_HOUR(j)
    WRITE(unit,'(I0,A,I0,A,L1)') b,';',ids(j,b),';teb_lshade;',bopts%LSHADE
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';urb_z0_town;',town_specs(1)
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_ctype_z0_o_z0h_rd;', &
      TRIM(z0h_specs(1))
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_ctype_z0_o_z0h_rf;', &
      TRIM(z0h_specs(2))
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_ctype_z0_o_z0h_town;', &
      TRIM(z0h_specs(3))
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_ctype_z0_o_z0h_gdn;', &
      TRIM(z0h_specs(4))
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_ctype_z0_o_z0h_grf;', &
      TRIM(z0h_specs(5))
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_ctype_z0_town_dyncorr;', &
      TRIM(topts%CTYPE_Z0_TOWN_DYNCORR)
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';urb_zd_town;',town_specs(2)
    WRITE(unit,'(I0,A,I0,A,A)') b,';',ids(j,b),';teb_ctype_zd_town_dyncorr;', &
      TRIM(topts%CTYPE_ZD_TOWN_DYNCORR)
    WRITE(unit,'(I0,A,I0,A,L1)') b,';',ids(j,b),';teb_lcbs_scheme;',topts%LCBS_SCHEME
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_tau_hw_thresh;',topts%XTAU_HW_THRESH
    WRITE(unit,'(I0,A,I0,A,ES26.17E3)') b,';',ids(j,b),';teb_tau_hw_width;',topts%XTAU_HW_WIDTH
    WRITE(unit,'(I0,A,I0,A,L1)') b,';',ids(j,b),';teb_snow_check;',topts%LSNOW_CHECK
  END DO
END DO
CLOSE(unit)
OPEN(NEWUNIT=unit,FILE=prefix//'materials.csv',STATUS='REPLACE',ACTION='WRITE',IOSTAT=rc)
CALL check_write(rc)
WRITE(unit,'(A)') CSV_MATERIAL_HEADER
DO b=1,SIZE(blocks)
  ASSOCIATE(tp=>blocks(b)%TPARAMS, bp=>blocks(b)%BPARAMS)
    DO j=1,blocks(b)%nvec
      CALL write_material_profile(unit,b,ids(j,b),'rf',tp%XD_ROOF(j,:),tp%XHC_ROOF(j,:),tp%XTC_ROOF(j,:))
      CALL write_material_profile(unit,b,ids(j,b),'rd',tp%XD_ROAD(j,:),tp%XHC_ROAD(j,:),tp%XTC_ROAD(j,:))
      CALL write_material_profile(unit,b,ids(j,b),'wl',tp%XD_WALL(j,:),tp%XHC_WALL(j,:),tp%XTC_WALL(j,:))
      CALL write_material_profile(unit,b,ids(j,b),'fl',bp%XD_FLOOR(j,:),bp%XHC_FLOOR(j,:),bp%XTC_FLOOR(j,:))
    END DO
  END ASSOCIATE
END DO
CLOSE(unit)
END SUBROUTINE

END MODULE TEB_OFFLINE_OUTPUT
