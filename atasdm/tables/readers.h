/*!
 * \file readers.h
 * \brief Routine definitions for reading ASDM XML tables and BDF binary files
 * \author Jamie Stevens
 * \version 0.2
 * \copyright GPLv3
 * \date 2023-Feb-23 Initial revision
 */

#ifndef ASDMLIB_TABLE_READERS_H
#define ASDMLIB_TABLE_READERS_H

#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include "include/dataset.h"
#include "include/errors.h"
#include "include/types.h"

#define BDF_MAX_AXES 16
#define BDF_MAX_POLS 4

/*!
 * \brief Spectral window descriptor parsed from BDF sdmDataHeader.xml
 */
typedef struct bdf_spw_info_s {
  int sw_idx;
  BasebandName swbb;
  unsigned long int num_spectral_point;
  int num_bin;
  NetSideband sideband;
  double scale_factor;
  int num_cross_pol;
  StokesParameter cross_pol_products[BDF_MAX_POLS];
  int num_sd_pol;
  StokesParameter sd_pol_products[BDF_MAX_POLS];
} BdfSpwInfo;

/*!
 * \brief Header metadata parsed from BDF sdmDataHeader.xml
 */
typedef struct bdf_header_s {
  ArrayTime start_time;
  int num_antenna;
  CorrelationMode correlation_mode;
  char project_path[ASDMLIB_DATASET_STRING_LENGTH];
  char data_oid[ASDMLIB_DATASET_STRING_LENGTH];

  int num_axes_cross;
  AxisName axes_cross[BDF_MAX_AXES];
  size_t cross_data_size;
  CrossDataTypes cross_data_type;

  int num_axes_auto;
  AxisName axes_auto[BDF_MAX_AXES];
  size_t auto_data_size;

  int num_axes_flags;
  AxisName axes_flags[BDF_MAX_AXES];
  size_t flags_size;

  size_t zero_lags_size;
  size_t actual_times_size;
  size_t actual_durations_size;

  int num_spw;
  BdfSpwInfo *spws;
} BdfHeader;

/*!
 * \brief One integration's metadata and binary payloads from a BDF file
 */
typedef struct bdf_integration_s {
  ArrayTime mid_time;
  Interval interval_ns;

  size_t cross_num_floats;
  float *cross_data;

  size_t auto_num_floats;
  float *auto_data;

  size_t flags_num;
  int32_t *flags;

  size_t actual_times_num;
  ArrayTime *actual_times;

  size_t actual_durations_num;
  ArrayTime *actual_durations;
} BdfIntegration;

/*!
 * \brief Streaming reader for an ASDMBinary MIME file
 */
typedef struct bdf_reader_s {
  FILE *fp;
  char boundary1[128];
  BdfHeader header;
  bool eof_reached;
} BdfReader;

/* XML table reading routines */
void read_asdm_table(DataSet *dataset, asdmlib_err *error);
void read_dataset(DataSet *dataset, asdmlib_err *error);

/* BDF binary MIME reading routines */
BdfReader *bdf_reader_open(DataSet *dataset, const char *data_uid_entity_id,
                           BdfHeader *hdr_out, asdmlib_err *error);
bool bdf_reader_next_integration(BdfReader *reader, BdfIntegration *integ_out,
                                 asdmlib_err *error);
void bdf_integration_free(BdfIntegration *integ);
void bdf_header_free(BdfHeader *hdr);
void bdf_reader_close(BdfReader *reader);

#endif
