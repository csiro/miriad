/*!
 * \file state.h
 * \brief Structure that describes a telescope state
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-5 Initial revision
 */

#ifndef ASDMLIB_TABLE_STATE_H
#define ASDMLIB_TABLE_STATE_H

#include <stdbool.h>
#include "include/types.h"

/*!
 * \brief Our type definition for the StateTable structure
 */
typedef struct state_table_s StateTable;

/*!
 * \brief Structure for the (A)SDM state table
 */
struct state_table_s {
  /*!
   * \brief The ID tag for this state
   */
  StateTag stateId;
  /*!
   * \brief The name of the calibration device
   */
  CalibrationDevice calDeviceName;
  /*!
   * \brief Is the data to be used for signal measurement?
   */
  bool sig;
  /*!
   * \brief Is the data to be used for reference measurement?
   */
  bool ref;
  /*!
   * \brief Is the beam on the sky?
   */
  bool onSky;
  /*!
   * \brief The weight to use for this data when combining it
   *        with other data
   */
  double weight;
  /*!
   * \brief This is a linked list
   */
  StateTable *next;
};

// Routines we have to deal with this table, in state.c.
StateTable *new_StateTable_row(StateTable **head, CalibrationDevice cal_device,
                               bool sig, bool ref, bool on_sky, double weight);
void free_StateTable_row(StateTable *row);
void free_StateTable(StateTable **head);

#endif
