/*!
 * \file execblock.h
 * \brief Structure that describes execution blocks in a dataset
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-7 Initial revision
 */

#ifndef ASDMLIB_TABLE_EXECBLOCK_H
#define ASDMLIB_TABLE_EXECBLOCK_H

#include <stdbool.h>
#include "include/types.h"
#include "tables/antenna.h"
#include "tables/sbsummary.h"

/*!
 * \brief Our type definition for the ExecBlockTable structure
 */
typedef struct execblock_table_s ExecBlockTable;

/*!
 * \brief Structure for the (A)SDM execution block table
 */
struct execblock_table_s {
  /*!
   * \brief The ID tag for this execution block, as created
   */
  ExecBlockTag execBlockId;
  /*!
   * \brief The ID tag for this execution block, as written to the file
   */
  ExecBlockTag used_execBlockId;
  /*!
   * \brief The start time of this execution block
   */
  ArrayTime startTime;
  /*!
   * \brief The end time of this execution block
   */
  ArrayTime endTime;
  /*!
   * \brief The number of the execution block
   */
  int execBlockNum;
  /*!
   * \brief The reference to the execution block in the archive
   */
  EntityRef execBlockUID;
  /*!
   * \brief The reference to the project in the archive
   */
  EntityRef projectUID;
  /*!
   * \brief The name of the array's configuration
   */
  char configName[TAG_LENGTH];
  /*!
   * \brief The name of the telescope
   */
  char telescopeName[TAG_LENGTH];
  /*!
   * \brief The name of the observer
   */
  char observerName[TAG_LENGTH];
  /*!
   * \brief The number of elements in the observing log
   */
  int numObservingLog;
  /*!
   * \brief The log of the observation during this execution block
   */
  char **observingLog;
  /*!
   * \brief The reference to the observing session
   */
  EntityRef sessionReference;
  /*!
   * \brief The length of the shortest baseline
   */
  double baseRangeMin;
  /*!
   * \brief The length of the longest baseline
   */
  double baseRangeMax;
  /*!
   * \brief The minor axis of the representative ellipse of baseline
   *        lengths
   */
  double baseRmsMinor;
  /*!
   * \brief The major axis of the representative ellipse of baseline
   *        lengths
   */
  double baseRmsMajor;
  /*!
   * \brief The baselines position angle
   */
  double basePa;
  /*!
   * \brief Indication of whether the execution block has been aborted
   *        (true), or has completed (false)
   */
  bool aborted;
  /*!
   * \brief The number of antennas
   */
  int numAntenna;
  /*!
   * \brief The IDs of the antennas
   */
  AntennaTag *antennaId;
  /*!
   * \brief The ID of the scheduling block summary
   */
  SBSummaryTag sBSummaryId;
  /*!
   * \brief The next scan number for this execution block
   */
  int nextScanNumber;
  /*!
   * \brief Has this execution block been used for a scan/subscan?
   */
  bool used;
  /*!
   * \brief This is a linked list
   */
  ExecBlockTable *next;
};

// Routines we have to deal with this table, in execblock.c.
ExecBlockTable *new_ExecBlockTable_row(
    ExecBlockTable **head, ArrayTime start_time, int execblock_num,
    EntityRef execblock_uid, SBSummaryTable *sbsummary_row, char *config_name,
    char *telescope_name, char *observer_name, EntityRef session,
    int num_antennas, AntennaTable **antennas);
void free_ExecBlockTable_row(ExecBlockTable *row);
void free_ExecBlockTable(ExecBlockTable **head);
void end_ExecBlockTable_row(ExecBlockTable *row, ArrayTime end_time);
void abort_ExecBlockTable_row(ExecBlockTable *row, ArrayTime abort_time);
void add_observing_log_entry(ExecBlockTable *row, char *log_message);
ExecBlockTable *find_ExecBlockTable_row(ExecBlockTable **head, ExecBlockTag id);
void ExecBlockTable_execblock_markused(ExecBlockTable** head, ExecBlockTag id);

#endif
