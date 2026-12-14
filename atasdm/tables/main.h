/*!
 * \file main.h
 * \brief Structure that describes a row in the MainTable
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jan-24 Initial revision
 */

#ifndef ASDMLIB_TABLE_MAIN_H
#define ASDMLIB_TABLE_MAIN_H

#include <stdint.h>
#include "include/types.h"

/*!
 * \brief Our type definition for the MainTable structure
 */
typedef struct main_table_s MainTable;

/*!
 * \brief Structure for the (A)SDM main table
 */
struct main_table_s {
  /*!
   * \brief The mid-point of the scheduled period
   */
  ArrayTime time;
  /*!
   * \brief Configuration description identifier
   */
  ConfigDescriptionTag configDescriptionId;
  /*!
   * \brief Field identifier
   */
  FieldTag fieldId;
  /*!
   * \brief Number of antennas
   */
  int numAntenna;
  /*!
   * \brief Time sampling mode
   */
  TimeSampling timeSampling;
  /*!
   * \brief Data sampling interval
   */
  Interval interval;
  /*!
   * \brief Number of integrations
   */
  int numIntegration;
  /*!
   * \brief Scan number
   */
  int scanNumber;
  /*!
   * \brief Subscan number
   */
  int subscanNumber;
  /*!
   * \brief Size of the binary data, as a number of bytes
   */
  int64_t dataSize;
  /*!
   * \brief Reference to the binary data
   */
  EntityRef dataUID;
  /*!
   * \brief State identifier
   *
   * This will be an array of size numAntenna, since this is the state of
   * each antenna.
   */
  StateTag *stateId;
  /*!
   * \brief ExecBlock identifier
   */
  ExecBlockTag execBlockId;
  /*!
   * \brief The main table can contain multiple rows, and we treat each row
   *        as a single entry on this linked list
   */
  MainTable *next;
};

// Routines we have to deal with this table, in main.c
MainTable *new_MainTable_row(MainTable **head, int num_antenna,
                             TimeSampling time_sampling, int scan_number,
                             int subscan_number, EntityRef data_uid,
                             ConfigDescriptionTag config_description_id,
                             ExecBlockTag execblock_id, FieldTag field_id,
                             StateTag *state_id);
void free_MainTable_row(MainTable *row);
void free_MainTable(MainTable **head);

#endif
