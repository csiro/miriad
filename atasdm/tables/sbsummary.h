/*!
 * \file sbsummary.h
 * \brief Structure that describes a scheduling block summary
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-8 Initial revision
 */

#ifndef ASDMLIB_TABLE_SBSUMMARY_H
#define ASDMLIB_TABLE_SBSUMMARY_H

#include "include/types.h"

/*!
 * \brief Our type definition for the SBSummary structure
 */
typedef struct sbsummary_table_s SBSummaryTable;

/*!
 * \brief Structure for the (A)SDM scheduleing block summary table
 */
struct sbsummary_table_s {
  /*!
   * \brief The ID tage for this scheduling block summary
   */
  SBSummaryTag sBSummaryId;
  /*!
   * \brief The reference to the scheduling block in the archive
   */
  EntityRef sbSummaryUID;
  /*!
   * \brief The reference to the project in the archive
   */
  EntityRef projectUID;
  /*!
   * \brief The reference to the observing unit set in the archive
   */
  EntityRef obsUnitSetUID;
  /*!
   * \brief A representative frequency for this scheduling block,
   *        in GHz
   */
  double frequency;
  /*!
   * \brief The frequency band
   */
  ReceiverBand frequencyBand;
  /*!
   * \brief The type of scheduling block
   */
  SBType sbType;
  /*!
   * \brief The duration of the scheduling block
   */
  Interval sbDuration;
  /*!
   * \brief The number of observing modes
   */
  int numObservingMode;
  /*!
   * \brief The observing modes
   */
  char **observingMode;
  /*!
   * \brief The number of repeats
   */
  int numberRepeats;
  /*!
   * \brief The number of scientific goals
   */
  int numScienceGoal;
  /*!
   * \brief The scientific goals
   */
  char **scienceGoal;
  /*!
   * \brief The number of weather constraints
   */
  int numWeatherConstraint;
  /*!
   * \brief The weather constraints
   */
  char **weatherConstraint;
  /*!
   * \brief The representative target direction
   */
  double centerDirection[2];
  /*!
   * \brief The reference frame associated with centerDirection
   */
  DirectionReferenceCode centerDirectionCode;
  /*!
   * \brief The equinox associated to centerDirectionCode, if
   *        required
   */
  ArrayTime centerDirectionEquinox;
  /*!
   * \brief This is a linked list
   */
  SBSummaryTable *next;
};

// Routines we have to deal with this table, in sbsummary.c.
SBSummaryTable *new_SBSummaryTable_row(
    SBSummaryTable **head, EntityRef sb_summary_uid, EntityRef project_uid,
    EntityRef obs_unit_set_uid, double frequency, ReceiverBand frequency_band,
    SBType sb_type, Interval sb_duration, int num_observing_modes,
    char **observing_modes, int num_repeats, int num_science_goals,
    char **science_goals, int num_weather_constraints,
    char **weather_constraints, double *center_direction,
    DirectionReferenceCode center_direction_code,
    ArrayTime center_direction_equinox);
void free_SBSummaryTable_row(SBSummaryTable *row);
void free_SBSummaryTable(SBSummaryTable **head);

#endif
