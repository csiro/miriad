/*!
 * \file subscan.h
 * \brief Structure that describes binary blobs in a dataset
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-14 Initial revision
 */

#ifndef ASDMLIB_TABLE_SUBSCAN_H
#define ASDMLIB_TABLE_SUBSCAN_H

#include <stdio.h>
#include "include/binarycomponents.h"
#include "include/binarydataset.h"
#include "include/types.h"
#include "tables/execblock.h"
#include "tables/field.h"
#include "tables/main.h"
#include "tables/scan.h"
#include "tables/state.h"

/*!
 * \brief Our type definition for the SubscanTable structure
 */
typedef struct subscan_table_s SubscanTable;

/*!
 * \brief Structure for the (A)SDM subscan table
 */
struct subscan_table_s {
  /*!
   * \brief The execution block ID
   */
  ExecBlockTag execBlockId;
  /*!
   * \brief The number of the scan this subscan belongs to
   */
  int scanNumber;
  /*!
   * \brief The subscan number
   */
  int subscanNumber;
  /*!
   * \brief The actual start time of the subscan
   */
  ArrayTime startTime;
  /*!
   * \brief The actual end time of the subscan
   */
  ArrayTime endTime;
  /*!
   * \brief The name of the observed field
   */
  char fieldName[TAG_LENGTH];
  /*!
   * \brief The intent of the subscan
   */
  SubscanIntent subscanIntent;
  /*!
   * \brief The number of integrations during the scan
   */
  int numIntegration;
  /*!
   * \brief The number of subintegrations per integration
   *
   * This array has length numIntegration.
   */
  int *numSubintegration;
  /*!
   * \brief The data acquisition mode during the subscan
   */
  SwitchingMode subscanMode;
  /*!
   * \brief The correlator calibration during the subscan
   */
  CorrelatorCalibration correlatorCalibration;
  /*!
   * \brief The number of configuration descriptions for this subscan
   */
  int num_configuration_descriptions;
  /*!
   * \brief The files containing the data from this subscan
   *
   * There is one file per configuration description.
   */
  BinaryMime **datafile;
  /*!
   * \brief The entity UID for each file
   */
  char **datafile_entity_id;
  /*!
   * \brief The MainTable entry for each file
   */
  MainTable **datafile_maintable_entry;
  /*!
   * \brief The sizes of the binary data
   *
   * There is one description per configuration description
   */
  BinaryComponentSizes *datafile_binary_sizes;
  /*!
   * \brief The number of integrations of binary data currently cached
   */
  int num_cached_integrations;
  /*!
   * \brief The cached binary data
   *
   * This is a 2D array of pointers. The first axis is the number
   * of configuration descriptions, and the second axis is the number of
   * cached integrations.
   */
  BinaryComponents ***cached_binary_components;
  /*!
   * \brief This is a linked list
   */
  SubscanTable *next;
};

// Routines we have to deal with this table, in subscan.c.
SubscanTable *new_SubscanTable_subscan(
    SubscanTable **head, MainTable **main_head, ScanTable *scan,
    ExecBlockTable *exec_block, const char *directory_base_name,
    const char *directory_output_name, const char *asdm_table_uid,
    ArrayTime start_time, FieldTable *field, int num_antennas, StateTag *state,
    SubscanIntent intent, SwitchingMode switching_mode,
    CorrelatorCalibration correlator_calibration, TimeSampling time_sampling,
    CrossDataTypes cross_data_type,
    asdmlib_err *error);
SubscanTable *latest_SubscanTable_row_scan(SubscanTable **head,
                                           int scan_number);
void close_SubscanTable_subscan(SubscanTable *row, asdmlib_err *error);
void free_SubscanTable_row(SubscanTable *row);
void free_SubscanTable(SubscanTable **head);

#endif
