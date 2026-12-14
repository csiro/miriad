/*!
 * \file switchcycle.h
 * \brief Structure that describes each step in a switching cycle
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-21 Initial revision
 */

#ifndef ASDMLIB_TABLE_SWITCHCYCLE_H
#define ASDMLIB_TABLE_SWITCHCYCLE_H

#include "include/types.h"

/*!
 * \brief Our type definition for the SwitchCycleTable structure
 */
typedef struct switchcycle_table_s SwitchCycleTable;

/*!
 * \brief Structure for the (A)SDM SwitchCycle table
 */
struct switchcycle_table_s {
  /*!
   * \brief The ID tag for this row
   */
  SwitchCycleTag switchCycleId;
  /*!
   * \brief The number of steps in this pattern
   */
  int numStep;
  /*!
   * \brief The weights given to each step
   *
   * This 1D array has length numStep.
   */
  double *weightArray;
  /*!
   * \brief The pointing direction offsets per step, in radians
   *
   * This 2D array has size numStep x 2 (one pair of offsets per step).
   */
  double **dirOffsetArray;
  /*!
   * \brief The frequencies offset per step, in Hz
   *
   * This 1D array has length numStep.
   */
  double *freqOffsetArray;
  /*!
   * \brief The duration of each step
   *
   * This 1D array has size numStep.
   */
  Interval *stepDurationArray;
  /*!
   * \brief The reference frame associated to the offsets
   */
  DirectionReferenceCode directionCode;
  /*!
   * \brief If required, the epoch associated to the reference frame
   */
  ArrayTime directionEquinox;
  /*!
   * \brief This is a linked list
   */
  SwitchCycleTable *next;
};

// Routines we have to deal with this table, in switchcycle.c.
SwitchCycleTable *new_SwitchCycleTable_row(
    SwitchCycleTable **head, int num_step, double *weight_array,
    double **dir_offset_array, double *freq_offset_array,
    Interval *step_duration_array, DirectionReferenceCode direction_code,
    ArrayTime direction_equinox);
void free_SwitchCycleTable_row(SwitchCycleTable *row);
void free_SwitchCycleTable(SwitchCycleTable **head);


#endif
