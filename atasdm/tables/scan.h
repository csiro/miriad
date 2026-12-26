/*!
 * \file scan.h
 * \brief Structure that describes a scan in a dataset
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-14 Initial revision
 */

#ifndef ASDMLIB_TABLE_SCAN_H
#define ASDMLIB_TABLE_SCAN_H

#include <libxml/parser.h>
#include <stdbool.h>
#include "include/tree.h"
#include "include/types.h"
#include "tables/configdescription.h"
#include "tables/correlatormode.h"
#include "tables/polarization.h"

/*!
 * \brief Structure to hold an array that maps IDs on an axis to an
 *        index in the binary data
 *
 * This is formed when a scan is made, and allows for O-1 indexing speed
 * instead of having to traverse the tree for every point.
 *
 * The heart of the structure is just a 1D array of integers, each element
 * being the index associated with some set of coordinates in the
 * multi-dimensional space.
 *
 * For example, if we have 4 axes, we might have the axis lengths:
 * 0 = 2
 * 1 = 21
 * 2 = 2048
 * 3 = 4
 *
 * This requires an array of length (2 * 21 * 2048 * 4) = 344064.

 * If one wanted to access the index for (0, 14, 2000, 2), then we would
 * form the index pointer 0 * (21 * 2048 * 4) + 14 * (2048 * 4) +
 * 2000 * (4) + 2 = 122690, and get our index from that location in the
 * 1D array.
 */
struct scan_binary_data_axes_indices_s {
  /*!
   * \brief The number of axes in the indices cache
   */
  int num_axes;
  /*!
   * \brief The length of each axis, which is determined by the largest
   *        value that each axis can be indexed by, minus the minimum
   *        possible value
   *
   * This 1D array has length num_axes.
   *
   * The way this works is as follows. Imagine that we have 15 config
   * descriptions in our scan. However, these 15 config descriptions
   * have IDs 14, 16, 18, 20, 21, 23, 25, 27, 29, 31, 33, 35, 37, 39, 41.
   * If we recognise that the minimum value is 14, then we don't need
   * to allocate 41 spaces, only (41 - 14) = 27 spaces for those 15
   * config descriptions. Then when we come to ask for an index, we
   * use the ID - 14 as the dimension index. This allows for fast access
   * with readily available information, with a smaller overhead.
   */
  unsigned long int *axis_length;
  /*!
   * \brief The minimum value for each axis, so that we can limit
   *        the size of the array required
   *
   * This 1D array has length num_axes.
   */
  unsigned long int *axis_minimum;
  /*!
   * \brief The array of indices mapping dimension indices to
   *        binary data positions
   *
   * This 1D array has length being the multiplication of all the
   * axes lengths.
   */
  unsigned long long int *binary_positions;

};

/*!
 * \brief Structure summarising the information relating to the binary
 *        data output
 */
struct scan_binary_data_info_s {
  /*!
   * \brief The configuration description table
   */
  ConfigDescriptionTable *configdescription;
  /*!
   * \brief The correlator mode table
   */
  CorrelatorModeTable *correlator;
  /*!
   * \brief The number of axes in the binary output
   */
  int num_axes;
  /*!
   * \brief The axis types
   */
  AxisName *axes_order;
  /*!
   * \brief The root node of a tree detailing how the axes
   *        sizes are configured
   */
  asdmlib_tree_node *axes_root_node;
  /*!
   * \brief The XML SDM data header
   */
  xmlDocPtr sdm_data_header_xml;
  /*!
   * \brief The XML root node, which will need to be
   *        altered for each subscan
   */
  xmlNodePtr sdm_data_header_rootnode;
  /*!
   * \brief The polarisation configuration for cross-correlation
   *        data
   */
  PolarizationTable *cross_pols;
  /*!
   * \brief The polarisation configuration for auto-correlation
   *        data
   */
  PolarizationTable *auto_pols;
  /*!
   * \brief The number of spectral windows in this config
   */
  int numSpectralWindows;
  /*!
   * \brief The ID of each spectral window in the config
   *
   * This 1D array has length numSpectralWindows.
   * This is only used to determine the index of the spectral window
   * when writing data during a scan.
   */
  int *spectralWindowId;
  /*!
   * \brief The index of each spectral window in the config,
   *        relative to whatever parent axis is present
   *
   * This 1D array has length numSpectralWindows.
   * This is only used to determine the index of the spectral window
   * when writing data during a scan.
   * This gets set when the scan is started.
   */
  int* spectralWindowIndex;
  /*!
   * \brief The precomputed binary data positions for
   *        cross-correlation data
   */
  struct scan_binary_data_axes_indices_s cross_binary_data_positions;
  /*!
   * \brief The precomputed binary data positions for
   *        auto-correlation data
   */
  struct scan_binary_data_axes_indices_s auto_binary_data_positions;
  /*!
   * \brief The precomputed binary data positions for
   *        flags data
   */
  struct scan_binary_data_axes_indices_s flags_binary_data_positions;
};

/*!
 * \brief Our type definition for the ScanTable structure
 */
typedef struct scan_table_s ScanTable;

/*!
 * \brief Structure for the (A)SDM scan table
 */
struct scan_table_s {
  /*!
   * \brief The execution block ID
   */
  ExecBlockTag execBlockId;
  /*!
   * \brief The scan number
   */
  int scanNumber;
  /*!
   * \brief The actual start time of the scan
   */
  ArrayTime startTime;
  /*!
   * \brief The actual end time of the scan
   */
  ArrayTime endTime;
  /*!
   * \brief The number of intents for this scan
   */
  int numIntent;
  /*!
   * \brief The number of subscans contained by this scan
   */
  int numSubscan;
  /*!
   * \brief The intents of this scan
   *
   * This array has length numIntent.
   */
  ScanIntent *scanIntent;
  /*!
   * \brief The calibration data types required for each intent
   *
   * This array has length numIntent.
   */
  CalDataOrigin *calDataType;
  /*!
   * \brief Indicates if the calibration was required to be performed online
   *
   * This array has length numIntent.
   */
  bool *calibrationOnLine;
  /*!
   * \brief Identifies the calibration function per intent
   *
   * This array has length numIntent.
   */
  CalibrationFunction *calibrationFunction;
  /*!
   * \brief Attaches this scan to a calibration set
   *
   * This array has length numIntent.
   */
  CalibrationSet *calibrationSet;
  /*!
   * \brief Identifies the antenna motion patterns used for the calibration
   *
   * This array has length numIntent
   */
  AntennaMotionPattern *calPattern;
  /*!
   * \brief The number of fields observed
   */
  int numField;
  /*!
   * \brief The names of the observed fields
   *
   * This string array has length numField.
   */
  char **fieldName;
  /*!
   * \brief The name of the observed source
   */
  char sourceName[TAG_LENGTH];
  /*!
   * \brief The number of configuration descriptions used in
   *        this scan
   */
  int num_configdescriptions;
  /*!
   * \brief The summary of each configuration description, so we
   *        know how to format the binary data
   */
  struct scan_binary_data_info_s *summary_configdescriptions;
  /*!
   * \brief Has this scan been used for a subscan?
   */
  bool used;
  /*!
   * \brief This is a linked list
   */
  ScanTable *next;
};

// Routines we have to deal with this table, in scan.c.
ScanTable *new_ScanTable_scan(ScanTable **head, ExecBlockTag exec_block_id,
			      int scan_number, int num_configdescriptions,
			      ConfigDescriptionTag *configdescriptions,
                              ArrayTime start_time,
                              int num_intent, ScanIntent *intents,
                              CalDataOrigin *cal_data_types,
                              bool *calibration_online,
                              CalibrationFunction *calibration_function,
                              CalibrationSet *calibration_set,
                              AntennaMotionPattern *cal_pattern,
                              const char *source_name);
void end_ScanTable_scan(ScanTable **head, ExecBlockTag exec_block_id,
			int scan_number, ArrayTime end_time);
void ScanTable_scan_markused(ScanTable** head, int scan_number);
void free_ScanTable_row(ScanTable *row);
void free_ScanTable(ScanTable **head);

#endif
