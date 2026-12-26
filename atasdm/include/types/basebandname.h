/*!
 * \file basebandname.h
 * \brief The definition of the BasebandName enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_BASEBANDNAME_H
#define ASDMLIB_TYPES_BASEBANDNAME_H

/*!
 * \brief The baseband name enumeration
 */
typedef enum {
  /*!
   * \brief Baseband not applicable
   */
  BASEBANDNAME_NOBB = 0,
  /*!
   * \brief Baseband one
   */
  BASEBANDNAME_BB_1,
  /*!
   * \brief Baseband two
   */
  BASEBANDNAME_BB_2,
  /*!
   * \brief Baseband three
   */
  BASEBANDNAME_BB_3,
  /*!
   * \brief Baseband four
   */
  BASEBANDNAME_BB_4,
  /*!
   * \brief Baseband five (not ALMA)
   */
  BASEBANDNAME_BB_5,
  /*!
   * \brief Baseband six (not ALMA)
   */
  BASEBANDNAME_BB_6,
  /*!
   * \brief Baseband seven (not ALMA)
   */
  BASEBANDNAME_BB_7,
  /*!
   * \brief Baseband eight (not ALMA)
   */
  BASEBANDNAME_BB_8,
  /*!
   * \brief All ALMA basebands (i.e. all available basebands)
   */
  BASEBANDNAME_BB_ALL,
  /*!
   * \brief Undocumented baseband
   */
  BASEBANDNAME_A1C1_3BIT,
  /*!
   * \brief Undocumented baseband
   */
  BASEBANDNAME_A2C2_3BIT,
  /*!
   * \brief Undocumented baseband
   */
  BASEBANDNAME_AC_8BIT,
  /*!
   * \brief Undocumented baseband
   */
  BASEBANDNAME_B1D1_3BIT,
  /*!
   * \brief Undocumented baseband
   */
  BASEBANDNAME_B2D2_3BIT,
  /*!
   * \brief Undocumented baseband
   */
  BASEBANDNAME_BD_8BIT,
  /*!
   * \brief The count of baseband names
   */
  BASEBANDNAME_COUNT
} BasebandName;

/*!
 * \brief The string array for the baseband names
 */
#define BASEBANDNAME_STRINGS                                                   \
  {                                                                            \
    "NOBB", "BB_1", "BB_2", "BB_3", "BB_4", "BB_5", "BB_6", "BB_7", "BB_8",    \
        "BB_ALL", "A1C1_3BIT", "A2C2_3BIT", "AC_8BIT", "B1D1_3BIT",            \
        "B2D2_3BIT", "BD_8BIT",                                                \
  }


#endif
