/*!
 * \file asdm.h
 * \brief The main include file for a user wanting to use the library
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jan-30 Initial revision
 */

#ifndef ASDMLIB_ASDM_H
#define ASDMLIB_ASDM_H

#include <complex.h>
#include <stdbool.h>
#include <stdint.h>
#include <time.h>
#include "include/errors.h"
#include "tables/configdescription.h"
#include "tables/scan.h"
#include "tables/station.h"

/*!
 * \brief A string length sufficient for all the purposes we need it for in
 *        the structure
 */
#define ASDMLIB_DATASET_STRING_LENGTH 100

/*!
 * \brief A string length sufficient to encode all the necessary information
 *        in a directory name
 */
#define ASDMLIB_DATASET_DIRECTORY_LENGTH (6 * ASDMLIB_DATASET_STRING_LENGTH)

/*!
 * \brief The name of a raw directory in a dataset
 */
#define ASDMLIB_DATASET_RAW_DIRECTORY_NAME "raw"
/* /\*! */
/*  * \brief The name of an archival directory in a dataset */
/*  *\/ */
/* #define ASDMLIB_DATASET_ARCHIVE_DIRECTORY_NAME "archive" */
/*!
 * \brief The name of the binary data directory in a dataset
 */
#define ASDMLIB_DATASET_BINARY_DIRECTORY_NAME "ASDMBinary"

/*!
 * \brief An enumeration for the dataset access modes we support
 * 
 * These are actually binary modifiers that can be OR-ed together.
 */
typedef enum {
  /*!
   * \brief Open dataset read-write
   */
  ASDM_DATASET_MODE_READ_WRITE = 1 << 0,
  /*!
   * \brief Open dataset read only
   */
  ASDM_DATASET_MODE_READ_ONLY = 1 << 1,
} asdm_dataset_mode;

struct dataset_s;

// Our routine definitions.
int dataset_open_read(const char *dataset_path, asdmlib_err *error);
struct dataset_s *dataset_get(int dataset_fd, asdmlib_err *error);
void remove_trailing_slashes(char *dirname);
char uid_gen(int n);
int uid_num(char c);
void uid_to_number(char *uid, double *n);
void number_to_uid(double n, char *uid);
double tm_to_mjd(struct tm *tm);
void dataset_base_uid(time_t start_time, char *project_code, char *uid);
void get_next_uid(char *next_uid, char *uid);
ArrayTime mjd_to_arraytime(double mjd);
int baseline_index(ConfigDescriptionTable *configdescription, int ant1_id,
		   int ant2_id);
int dataset_open(char *telescope_name, char *instrument_name,
		 char *project_code, char *semester_name,
		 time_t *start_time, char *base_directory,
		 char *dataset_directory,
		 int dataset_mode, asdmlib_err *error);
void dataset_close(int dataset_fd, asdmlib_err *error);
char *dataset_get_root_uid(int dataset_fd, asdmlib_err *error);
bool dataset_check_writable(int dataset_fd, asdmlib_err *error);
int dataset_add_station(int dataset_fd, char *station_name,
			double station_xpos, double station_ypos,
			double station_zpos, StationType station_type,
			asdmlib_err *error);
int dataset_add_antenna(int dataset_fd, char *antenna_name,
			AntennaMake antenna_make, AntennaType antenna_type,
			double antenna_diameter, double antenna_xpos,
			double antenna_ypos, double antenna_zpos,
			double phase_xoffset, double phase_yoffset,
			double phase_zoffset, ArrayTime time, int station_id,
			asdmlib_err *error);
void dataset_add_weather_data(int dataset_fd, int station_id, double period_mjd,
			      double period_validity, double temperature,
			      double pressure, double humidity,
			      double wind_speed, double wind_direction,
			      double wind_speed_max,
			      asdmlib_err *error);
int dataset_add_schedulingblock_summary(
    int dataset_fd, char *schedblock_archive_uid,
    char *schedblock_archive_partid, char *project_archive_uid,
    char *project_archive_partid, char *obsunit_archive_uid,
    char *obsunit_archive_partid, double frequency, ReceiverBand frequency_band,
    SBType sb_type, double duration_minutes, int num_observing_modes,
    char **observing_modes, int num_repeats, int num_science_goals,
    char **science_goals, int num_weather_constraints,
    char **weather_constraints, double representative_ra,
    double representative_dec, DirectionReferenceCode representative_epoch,
    double representative_epoch_mjd, asdmlib_err *error);
int execution_block_start(int dataset_fd, double start_mjd, int num,
                          char *config_name, char *observer_name,
                          char *telescope_name, char *execblock_archive_uid,
                          char *execblock_archive_partid,
                          char *execblock_archive_type_name, int sbsummary_id,
                          char *session_uid, char *session_partid,
                          int num_antennas, int *antenna_ids,
                          asdmlib_err *error);
void execution_block_end(int dataset_fd, int execblock_id, double end_mjd,
			 asdmlib_err *error);
void execution_block_abort(int dataset_fd, int execblock_id, double abort_mjd,
			   asdmlib_err *error);
int dataset_add_spectral_window_simple(
    int dataset_fd, BasebandName baseband_name, NetSideband net_sideband,
    unsigned long int num_chan, double ref_freq, double ref_chan,
    SidebandProcessingMode sideband_processing_mode, double total_bandwidth,
    WindowFunction window_function, int num_bin, double chan_freq_start,
    double chan_freq_step, double chan_width, CorrelationBit correlation_bit,
    double effective_bw, FrequencyReferenceCode meas_freq_ref, char *sw_name,
    bool oversampling, bool quantization, double resolution,
    asdmlib_err *error);
int dataset_add_receiver(int dataset_fd, int spectral_window_id, double mjd,
                         char *receiver_name, ReceiverBand frequency_band,
                         ReceiverSideband receiver_sideband, int num_lo,
                         double *freq_lo, NetSideband *sideband_lo,
                         asdmlib_err *error);
void dataset_end_receiver(int dataset_fd, int receiver_id, double end_mjd,
                          asdmlib_err* error);
int dataset_add_feed(int dataset_fd, int num_receptors, int receiver_id,
                     PolarizationType *polarization_types,
                     double *receptor_angles, double **beam_offsets,
                     double **focus_reference, int antenna_id,
                     asdmlib_err *error);
int dataset_add_switchcycle(int dataset_fd, int num_step, double *weight_array,
                            double **dir_offset_array,
                            double *freq_offset_array,
                            double *step_duration_array,
                            DirectionReferenceCode direction_code,
                            double direction_equinox_mjd, asdmlib_err *error);
int dataset_add_polarization(int dataset_fd, int num_corr,
                             StokesParameter *corr_type,
                             PolarizationType **corr_product,
                             asdmlib_err *error);
int dataset_add_polarization(int dataset_fd, int num_corr,
                             StokesParameter *corr_type,
                             PolarizationType **corr_product,
                             asdmlib_err *error);
int dataset_add_polarization_datadescription(int dataset_fd,
                                             int polarization_id,
                                             int spectral_window_id,
                                             asdmlib_err *error);
int dataset_add_holography_datadescription(int dataset_fd, int holography_id,
                                           int spectral_window_id,
                                           asdmlib_err *error);
int dataset_add_correlatormode(int dataset_fd, int num_baseband,
                               BasebandName *baseband_names,
                               int *baseband_configs, AccumMode accum_mode,
                               int num_bins, int num_axes, AxisName *axes_order,
                               FilterMode *filter_mode,
                               CorrelatorName correlator_name,
                               CorrelatorType correlator_type,
                               asdmlib_err *error);
int dataset_add_processor(int dataset_fd, ProcessorType processor_type,
                          ProcessorSubType processor_sub_type, int mode_id,
                          asdmlib_err *error);
int dataset_add_configdescription(
    int dataset_fd, int num_antenna, int *antenna_id, int num_feed,
    int *feed_id, int num_data_description, int *data_description_id,
    int *switch_cycle_id, int num_atm_phase_correction,
    AtmPhaseCorrection *atm_phase_correction, int processor_id,
    CorrelationMode correlation_mode, ProcessorType processor_type,
    SpectralResolutionType spectral_type, asdmlib_err *error);
int dataset_add_source(int dataset_fd, int spectral_window_id, double mjd,
                       char *source_name, double left_coord, double right_coord,
                       double left_proper_motion, double right_proper_motion,
                       char *source_code, DirectionReferenceCode direction_code,
                       double direction_equinox_mjd, asdmlib_err *error);
int dataset_add_field(int dataset_fd, int source_id, char *field_name,
                      char *field_code, DirectionReferenceCode direction_code,
                      double direction_equinox_mjd, int num_poly, double mjd,
                      double **delay_dir, double **phase_dir,
                      double **reference_dir, asdmlib_err *error);
int dataset_add_state(int dataset_fd, CalibrationDevice cal_device, bool sig,
                      bool ref, bool on_sky, double weight,
                      asdmlib_err *error);
unsigned long long int scan_binary_position_index(
    struct scan_binary_data_info_s* summary_configdescription,
    ComponentSizes data_component, unsigned long int* axis_pos);
void dataset_scan_fill_binary_position_cache(
    int dataset_fd, struct scan_binary_data_info_s* summary_configdescription,
    ComponentSizes data_component, int curr_order, unsigned long int* axis_pos,
    unsigned long int* axis_index);
int dataset_start_scan(int dataset_fd, int execblock_id,
                       int num_configdescriptions, int *configdescription_ids,
		       int num_axes, AxisName *axes_order,
                       double start_mjd, int num_intents, ScanIntent *intents,
                       CalDataOrigin *cal_data_types, bool *calibration_online,
                       CalibrationFunction *calibration_functions,
                       CalibrationSet *calibration_sets,
                       AntennaMotionPattern *calibration_patterns,
                       const char *scan_name, asdmlib_err *error);
void dataset_end_scan(int dataset_fd, int scan_number, double end_mjd,
		      asdmlib_err *error);
asdmlib_integration *dataset_open_integration(
    int dataset_fd, int scan_number, SubscanIntent intent,
    SwitchingMode switching_mode, CorrelatorCalibration correlator_calibration,
    CrossDataTypes cross_data_type, int field_id, int num_antennas,
    int *state_id, double mjd, double duration, asdmlib_err *error);
void dataset_close_integration(int dataset_fd,
                               asdmlib_integration *integration_number,
                               int num_subintegrations,
			       asdmlib_err *error);
void dataset_integration_add_data(int dataset_fd,
                                  asdmlib_integration *integration_number,
                                  int configdescription_id, int ant1_id,
                                  int ant2_id, int spectralwindow_id,
                                  const char *pol_name, unsigned long int chan_number,
                                  float real_data, float imag_data,
                                  int32_t flag_value, bool change_flag,
				  asdmlib_err *error);
void dataset_integration_add_bulkdata(int dataset_fd, asdmlib_integration *integration_number,
				      int configdescription_id, int ant1_id, int ant2_id,
				      int spectralwindow_id, const char *pol_name,
				      unsigned long int chan_first,
				      unsigned long int chan_last,
				      float complex *chan_data, float complex *additional_data,
				      int32_t flag_value, bool change_flag, asdmlib_err *error);
double dataset_get_spectral_window_resolution(int dataset_fd, int swid,
                                              asdmlib_err* error);
char* dataset_get_output_directory(int dataset_fd, asdmlib_err* error);
size_t dataset_get_size(int dataset_fd, asdmlib_err* error);
struct timespec dataset_get_write_time(int dataset_fd, asdmlib_err *error);
void dataset_add_flag(int dataset_fd, const char* reason, double mjd_start,
                      double mjd_end, int num_antennas, int* antennas,
                      int num_pols, PolarizationType* pols, int num_sw,
                      int* sws, asdmlib_err* error);
void dataset_add_tsys(int dataset_fd, double mjd_start, double mjd_end,
                      int ant_id, int spectralwindow_id, int feed_id,
                      int num_receptor, int num_chans, double* sdo, double* gtp,
                      double** tant, double** tsys, double** tanttsys,
                      asdmlib_err* error);

#endif
