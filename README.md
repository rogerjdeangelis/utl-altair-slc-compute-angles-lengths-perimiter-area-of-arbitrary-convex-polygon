# utl-altair-slc-compute-angles-lengths-perimiter-area-of-arbitrary-convex-polygon
Altair slc compute angles lengths perimiter area of arbitrary convex hull polygon
    %let pgm=utl-altair-slc-compute-angles-lengths-perimiter-area-of-arbitrary-convex-polygon;

    %stop_submission;

    Altair slc compute angles lengths perimiter area of arbitrary convex hull polygon

    Too long to post on a list, see github
    https://github.com/rogerjdeangelis/utl-altair-slc-compute-angles-lengths-perimiter-area-of-arbitrary-convex-polygon

    related to
    https://community.altair.com/discussion/5712

    There is also a easy python solution

     Listing points counter clockwise is prefered

     Problem (create this plot)

     You can divide the polygon into

       Rectangle              1x2    area  2 units
       Right Triangle        .5*1*2  area  1 units
       Equilateral Triangle  ,5*2*2  area  2 units
                                     ------------
                                     total 5 units
                    X
          -1        0        1
       -------------+--------+--------+----------------------
       | Listing points counter clockwise is prefered       |
       |                                                    |
     Y |              3  1    4    WORKX.CUSTOM_POLYGON     | Y
     4 +             /*------*                              + 4
       |            /116° 90°|      vertex  x  y            |
       |           /         |                              |
       |      2.2 /          |         1    0  0            |
     3 +         /           | 2       2   -1  2            + 3
       |        /            |         3    0  4            |
       |       /             |         4    1  4            |
       |    2 /              |         5    1  2            |
     2 +     * 126°    153° * 5                             + 2
       |     \             /    WORKX.SUMMARY               |
       |      \           /       metric    value    units  |
       |       \         /                                  |
     1 +   2.2  \       /       vertices   5.0000    count  + 1
       |         \ 53° / 2.2   Perimeter   9.7082    units  |
       |          \   /             Area   5.0000 sq units  |
       |           \ /        sum angles 540.0000  degrees  |
     0 +            * 1                                     + 0
       ----+--------+--------+-------------------------------
       |  -1        0        1                              |
       |                             @ sqrt(5)              |
       | WORKX.PROPS                                        |
       |                FROM    TO                          |
       | VERTEX  X Y   VERTEX VERTEX    LENGTH    ANGLES    |
       |                                                    |
       |    1    0 0      1      2      2.2361@    53.13    |
       |    2   -1 2      2      3      2.2361    126.87    |
       |    3    0 4      3      4      1.0000    116.57    |
       |    4    1 4      4      5      2.0000     90.00    |
       |    5    1 2      5      1      2.2361    153.43    |
       |                                                    |
       ----+--------+--------+-------------------------------
          -1        0        1
                    X
    ---*/

    also a graphic at
    https://github.com/rogerjdeangelis/utl-altair-slc-compute-angles-lengths-perimiter-area-of-arbitrary-convex-polygon/blob/main/custom_polygon.png

    /*                   _
    (_)_ __  _ __  _   _| |_
    | | `_ \| `_ \| | | | __|
    | | | | | |_) | |_| | |_
    |_|_| |_| .__/ \__,_|\__|
            |_|
    */

    /*--- CUSTOM POLYGON JUST ADD SIDES FOR OTHER BEST IF YOU CREATE A CONVEX HULL ---*/

    library workx "d:/wpswrkx"; /*--- do in autoexec ---*/

    proc datasets lib=workx kill;
    run;quit;

    options validvarname=v7;

    data workx.custom_polygon;
      input vertex x y ;
    cards4;
    1  0 0
    2 -1 2
    3  0 4
    4  1 4
    5  1 2
    ;;;;
    run;quit;

    /*----

    options ls=64 ps=32;
    proc plot data=workx.custom_polygon(
     rename=y=y123456789012345678901234567890);
      plot y123456789012345678901234567890*x='*' $ vertex/ box;
    run;quit;
    options ls=255 ps=100;

    ---*/

    %utlfkil(d:/png/custom_polygon.png);

    options set=RHOME "C:\Progra~1\R\R-4.5.2\bin\r";
    proc r;
    export data=workx.custom_polygon  r=custom_polygon;
    submit;
    library(sqldf)
    options(sqldf.dll = "d:/dll/sqlean.dll")

    # ============================================
    # CUSTOM CONVEX POLYGON ANALYZER
    # ============================================

    # Load required library
    library(ggplot2)

    # ============================================
    # FUNCTION: Analyze any convex polygon
    # ============================================

    analyze_convex_polygon <- function(polygon_df) {
      n <- nrow(polygon_df)
      vertices <- as.matrix(polygon_df[, c("x", "y")])
      vertices_cyclic <- rbind(vertices, vertices[1,])

      # Calculate side lengths
      side_lengths <- numeric(n)
      for (i in 1:n) {
        side_vector <- vertices_cyclic[i+1,] - vertices_cyclic[i,]
        side_lengths[i] <- sqrt(sum(side_vector^2))
      }

      # Calculate interior angles
      interior_angles <- numeric(n)
      for (i in 1:n) {
        prev_idx <- ifelse(i == 1, n, i-1)
        next_idx <- ifelse(i == n, 1, i+1)
        v1 <- vertices[prev_idx,] - vertices[i,]
        v2 <- vertices[next_idx,] - vertices[i,]
        cos_angle <- sum(v1 * v2) / (sqrt(sum(v1^2)) * sqrt(sum(v2^2)))
        cos_angle <- max(-1, min(1, cos_angle))
        interior_angles[i] <- acos(cos_angle) * 180 / pi
      }

      # Calculate perimeter and area
      perimeter <- sum(side_lengths)
      area <- 0.5 * abs(sum(vertices_cyclic[1:n,1] * vertices_cyclic[2:(n+1),2] -
                             vertices_cyclic[2:(n+1),1] * vertices_cyclic[1:n,2]))

      # Create output dataframes
      sides_df <- data.frame(
        side = 1:n,
        from_vertex = 1:n,
        to_vertex = c(2:n, 1),
        length = round(side_lengths, 4)
      )

      angles_df <- data.frame(
        vertex = 1:n,
        angle_degrees = round(interior_angles, 2)
      )

      summary_df <- data.frame(
        metric = c("Number of vertices", "Perimeter", "Area", "Sum of angles"),
        value = c(n, round(perimeter, 4), round(area, 4), round(sum(interior_angles), 2)),
        expected = c(NA, NA, NA, (n-2)*180),
        units = c("count", "units", "sq units", "degrees")
      )

      return(list(
        vertices = polygon_df,
        sides = sides_df,
        angles = angles_df,
        summary = summary_df,
        n = n
      ))
    }
    # ============================================
    # FUNCTION: Plot convex polygon
    # ============================================

    plot_convex_polygon <- function(results) {
      n <- results$n
      vertices <- results$vertices
      plot_data <- rbind(vertices, vertices[1,])

      # Create side labels
      side_labels <- data.frame(
        x = numeric(n),
        y = numeric(n),
        label = character(n)
      )

      for (i in 1:n) {
        if (i < n) {
          side_labels$x[i] <- (vertices$x[i] + vertices$x[i+1]) / 2
          side_labels$y[i] <- (vertices$y[i] + vertices$y[i+1]) / 2
        } else {
          side_labels$x[i] <- (vertices$x[n] + vertices$x[1]) / 2
          side_labels$y[i] <- (vertices$y[n] + vertices$y[1]) / 2
        }
        side_labels$label[i] <- paste0("s", i, "=", round(results$sides$length[i], 1))
      }

      # Determine polygon name
      polygon_names <- c("Triangle", "Quadrilateral", "Pentagon", "Hexagon",
                         "Heptagon", "Octagon", "Nonagon", "Decagon")
      polygon_name <- ifelse(n <= 8, polygon_names[n-2], paste0(n, "-gon"))

      # Create plot
      p <- ggplot() +
        geom_polygon(data = plot_data, aes(x = x, y = y),
                     fill = "lightblue", color = "blue", alpha = 0.3, size = 1) +
        geom_point(data = vertices, aes(x = x, y = y), color = "red", size = 4) +
        geom_text(data = vertices, aes(x = x, y = y, label = paste0("V", vertex)),
                  hjust = -0.3, vjust = -0.3, size = 5, fontface = "bold") +
        geom_text(data = side_labels, aes(x = x, y = y, label = label),
                  size = 3.5, color = "darkgreen") +
        coord_equal() +
        theme_minimal() +
        labs(title = paste("Custom", polygon_name),
             subtitle = paste(n, "vertices - side lengths (green) and angles (purple)"),
             x = "X coordinate", y = "Y coordinate") +
        theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
              plot.subtitle = element_text(hjust = 0.5, size = 12))

      # Add angle labels
      for (i in 1:n) {
        p <- p + annotate("text",
                          x = vertices$x[i] * 1.15,
                          y = vertices$y[i] * 1.15,
                          label = paste0(round(results$angles$angle_degrees[i], 1), "°"),
                          size = 3.5, color = "purple", fontface = "bold")
      }

      return(p)
    }


    # ============================================
    # RUN ANALYSIS
    # ============================================

    cat("\n?? INPUT DATAFRAME: Polygon Vertices")
    cat("\n", paste(rep("-", 40), collapse = ""), "\n")
    print(custom_polygon)

    # Analyze the polygon
    results <- analyze_convex_polygon(custom_polygon)

    # Display results
    cat("\n?? OUTPUT DATAFRAME 1: Side Lengths")
    cat("\n", paste(rep("-", 40), collapse = ""), "\n")
    print(results$sides)

    cat("\n?? OUTPUT DATAFRAME 2: Interior Angles")
    cat("\n", paste(rep("-", 40), collapse = ""), "\n")
    print(results$angles)

    cat("\n?? OUTPUT DATAFRAME 3: Summary Statistics")
    cat("\n", paste(rep("-", 40), collapse = ""), "\n")
    print(results$summary)

    # Verification
    cat("\n? VERIFICATION")
    cat("\n", paste(rep("-", 40), collapse = ""), "\n")
    cat("Sum of angles:", round(sum(results$angles$angle_degrees), 2), "°")
    cat("\nExpected sum:", (results$n - 2) * 180, "°")
    cat("\nDifference:", abs(round(sum(results$angles$angle_degrees) - (results$n - 2) * 180, 10)), "°")
    cat("\nPolygon is convex: YES (by construction)")

    # ============================================
    # VISUALIZATION - Save to PNG file
    # ============================================

    cat("\n\n>>> GENERATING PLOT...\n")

    # Create the plot object using the results object (single argument)
    my_plot <- plot_convex_polygon(results)

    # Save to PNG file
    png_file <- "d:/png/custom_polygon.png"
    png(png_file, width = 800, height = 600, units = "px", res = 100)
    print(my_plot)
    dev.off()


    # ============================================
    # EXPORTED DATAFRAMES
    # ============================================

    sides    <- results$sides
    angles   <- results$angles
    summary  <- results$summary

    props <- sqldf('
      select
          l.vertex
         ,l.x
         ,l.y
         ,c.from_vertex
         ,c.to_vertex
         ,c.length
         ,r.angle_degrees as angles
      from
         custom_polygon as l
         left join sides  as c on l.vertex = c.side
         left join angles as r on l.vertex = r.vertex
      ')
    endsubmit;

    import r=props    data=workx.props   ;
    import r=summary  data=workx.summary ;
    run;

    proc print data=workx.summary(drop=expected) split='_';
    run;
    proc print data=workx.props split='_';
    run;

    /**************************************************************************************************************************/
    /*  PARENY SLC                                                                                                            */
    /* WORKX.PROPS total obs=5                                                                                                */
    /*                              FROM_                                                                                     */
    /* Obs    VERTEX     X    Y    VERTEX    TO_VERTEX    LENGTH    ANGLES                                                    */
    /*                                                                                                                        */
    /*  1        1       0    0       1          2        2.2361     53.13                                                    */
    /*  2        2      -1    2       2          3        2.2361    126.87                                                    */
    /*  3        3       0    4       3          4        1.0000    116.57                                                    */
    /*  4        4       1    4       4          5        2.0000     90.00                                                    */
    /*  5        5       1    2       5          1        2.2361    153.43                                                    */
    /*                                                                                                                        */
    /* WORKX.SUMMARY total obs=5                                                                                              */
    /*                                                                                                                        */
    /*  METRIC                 VALUE     UNITS                                                                                */
    /*                                                                                                                        */
    /*  Number of vertices      5.000    count                                                                                */
    /*  Perimeter               9.708    units                                                                                */
    /*  Area                    5.000    sq units                                                                             */
    /*  Sum of angles         540.000    degrees                                                                              */
    /*                                                                                                                        */
    /*------------------------------------------------------------------------------------------------------------------------*/
    /*                                                                                                                        */
    /* R Listing                                                                                                              */
    /*                                                                                                                        */
    /* Altair SLC                                                                                                             */
    /* Altair SLC                                                                                                             */
    /*                                                                                                                        */
    /* ?? INPUT DATAFRAME: Polygon Vertices> cat("\n", paste(rep("-", 40), collapse = ""), "\n")                              */
    /*  ----------------------------------------                                                                              */
    /*   vertex  x y                                                                                                          */
    /* 1      1  0 0                                                                                                          */
    /* 2      2 -1 2                                                                                                          */
    /* 3      3  0 4                                                                                                          */
    /* 4      4  1 4                                                                                                          */
    /* 5      5  1 2                                                                                                          */
    /* ?? OUTPUT DATAFRAME 1: Side Lengths> cat("\n", paste(rep("-", 40), collapse = ""), "\n")                               */
    /*  ----------------------------------------                                                                              */
    /*   side from_vertex to_vertex length                                                                                    */
    /* 1    1           1         2 2.2361                                                                                    */
    /* 2    2           2         3 2.2361                                                                                    */
    /* 3    3           3         4 1.0000                                                                                    */
    /* 4    4           4         5 2.0000                                                                                    */
    /* 5    5           5         1 2.2361                                                                                    */
    /* ?? OUTPUT DATAFRAME 2: Interior Angles> cat("\n", paste(rep("-", 40), collapse = ""), "\n")                            */
    /*  ----------------------------------------                                                                              */
    /*   vertex angle_degrees                                                                                                 */
    /* 1      1         53.13                                                                                                 */
    /* 2      2        126.87                                                                                                 */
    /* 3      3        116.57                                                                                                 */
    /* 4      4         90.00                                                                                                 */
    /* 5      5        153.43                                                                                                 */
    /* ?? OUTPUT DATAFRAME 3: Summary Statistics> cat("\n", paste(rep("-", 40), collapse = ""), "\n")                         */
    /*  ----------------------------------------                                                                              */
    /*               metric    value expected    units                                                                        */
    /* 1 Number of vertices   5.0000       NA    count                                                                        */
    /* 2          Perimeter   9.7082       NA    units                                                                        */
    /* 3               Area   5.0000       NA sq units                                                                        */
    /* 4      Sum of angles 540.0000      540  degrees                                                                        */
    /* ? VERIFICATION> cat("\n", paste(rep("-", 40), collapse = ""), "\n")                                                    */
    /*  ----------------------------------------                                                                              */
    /*                                                                                                                        */
    /* Sum of angles: 540 °> cat("\nExpected sum:", (results$n - 2) * 180, "°")                                               */
    /* Expected sum: 540 °> cat("\nDifference:",                                                                              */
    /*  abs(round(sum(results$angles$angle_degrees) - (results$n - 2) * 180, 10)), "°")                                       */
    /*                                                                                                                        */
    /* Difference: 0 °> cat("\nPolygon is convex: YES (by construction)")                                                     */
    /* Polygon is convex: YES (by construction)>                                                                              */
    /**************************************************************************************************************************/
    /*
    | | ___   __ _
    | |/ _ \ / _` |
    | | (_) | (_| |
    |_|\___/ \__, |
             |___/
    */

    1                                          Altair SLC          14:02 Sunday, March  1, 2026

    NOTE: Copyright 2002-2025 World Programming, an Altair Company
    NOTE: Altair SLC 2026 (05.26.01.00.000758)
          Licensed to Roger DeAngelis
    NOTE: This session is executing on the X64_WIN11PRO platform and is running in 64 bit mode

    NOTE: AUTOEXEC processing beginning; file is C:\wpsoto\autoexec.sas
    NOTE: AUTOEXEC source line
    1       +  ï»¿ods _all_ close;
               ^
    ERROR: Expected a statement keyword : found "?"
    NOTE: Library workx assigned as follows:
          Engine:        SAS7BDAT
          Physical Name: d:\wpswrkx

    NOTE: Library slchelp assigned as follows:
          Engine:        WPD
          Physical Name: C:\Progra~1\Altair\SLC\2026\sashelp

    NOTE: Library worksas assigned as follows:
          Engine:        SAS7BDAT
          Physical Name: d:\worksas

    NOTE: Library workwpd assigned as follows:
          Engine:        WPD
          Physical Name: d:\workwpd


    LOG:  14:02:21
    NOTE: 1 record was written to file PRINT

    NOTE: The data step took :
          real time : 0.032
          cpu time  : 0.015


    NOTE: AUTOEXEC processing completed


    Altair SLC

    The DATASETS Procedure

             Directory

    Libref           WORKX
    Engine           SAS7BDAT
    Physical Name    d:\wpswrkx
    1          /*--- CUSTOM POLYGON JUST ADD SIDES FOR OTHER BEST IF YOU CREATE A CONVEX HULL ---*/
    2
    3         proc datasets lib=workx kill;
    NOTE: No matching members in directory
    4         run;quit;
    NOTE: Procedure datasets step took :
          real time : 0.016
          cpu time  : 0.015


    5
    6         options validvarname=v7;
    7
    8         data workx.custom_polygon;
    9           input vertex x y ;
    10        cards4;

    NOTE: Data set "WORKX.custom_polygon" has 5 observation(s) and 3 variable(s)
    NOTE: The data step took :
          real time : 0.015
          cpu time  : 0.000


    11        1  0 0
    12        2 -1 2
    13        3  0 4
    14        4  1 4
    15        5  1 2
    16        ;;;;
    17        run;quit;
    18
    19        /*----
    20
    21        options ls=64 ps=32;
    22        proc plot data=workx.custom_polygon(
    23         rename=y=y123456789012345678901234567890);
    24          plot y123456789012345678901234567890*x='*' $ vertex/ box;
    25        run;quit;
    26        options ls=255 ps=100;
    27
    28        ---*/
    29
    30        %utlfkil(d:/png/custom_polygon.png);
    31
    32        options set=RHOME "C:\Progra~1\R\R-4.5.2\bin\r";
    33        proc r;
    NOTE: Using R version 4.5.2 (2025-10-31 ucrt) from C:\Program Files\R\R-4.5.2
    34        export data=workx.custom_polygon  r=custom_polygon;
    NOTE: Creating R data frame 'custom_polygon' from data set 'WORKX.custom_polygon'

    35        submit;
    36        library(sqldf)
    37        options(sqldf.dll = "d:/dll/sqlean.dll")
    38
    39        # ============================================
    40        # CUSTOM CONVEX POLYGON ANALYZER
    41        # ============================================
    42
    43        # Load required library
    44        library(ggplot2)
    45
    46        # ============================================
    47        # FUNCTION: Analyze any convex polygon
    48        # ============================================
    49
    50        analyze_convex_polygon <- function(polygon_df) {
    51          n <- nrow(polygon_df)
    52          vertices <- as.matrix(polygon_df[, c("x", "y")])
    53          vertices_cyclic <- rbind(vertices, vertices[1,])
    54
    55          # Calculate side lengths
    56          side_lengths <- numeric(n)
    57          for (i in 1:n) {
    58            side_vector <- vertices_cyclic[i+1,] - vertices_cyclic[i,]
    59            side_lengths[i] <- sqrt(sum(side_vector^2))
    60          }
    61
    62          # Calculate interior angles
    63          interior_angles <- numeric(n)
    64          for (i in 1:n) {
    65            prev_idx <- ifelse(i == 1, n, i-1)
    66            next_idx <- ifelse(i == n, 1, i+1)
    67            v1 <- vertices[prev_idx,] - vertices[i,]
    68            v2 <- vertices[next_idx,] - vertices[i,]
    69            cos_angle <- sum(v1 * v2) / (sqrt(sum(v1^2)) * sqrt(sum(v2^2)))
    70            cos_angle <- max(-1, min(1, cos_angle))
    71            interior_angles[i] <- acos(cos_angle) * 180 / pi
    72          }
    73
    74          # Calculate perimeter and area
    75          perimeter <- sum(side_lengths)
    76          area <- 0.5 * abs(sum(vertices_cyclic[1:n,1] * vertices_cyclic[2:(n+1),2] -
    77                                 vertices_cyclic[2:(n+1),1] * vertices_cyclic[1:n,2]))
    78
    79          # Create output dataframes
    80          sides_df <- data.frame(
    81            side = 1:n,
    82            from_vertex = 1:n,
    83            to_vertex = c(2:n, 1),
    84            length = round(side_lengths, 4)
    85          )
    86
    87          angles_df <- data.frame(
    88            vertex = 1:n,
    89            angle_degrees = round(interior_angles, 2)
    90          )
    91
    92          summary_df <- data.frame(
    93            metric = c("Number of vertices", "Perimeter", "Area", "Sum of angles"),
    94            value = c(n, round(perimeter, 4), round(area, 4), round(sum(interior_angles), 2)),
    95            expected = c(NA, NA, NA, (n-2)*180),
    96            units = c("count", "units", "sq units", "degrees")
    97          )
    98
    99          return(list(
    100           vertices = polygon_df,
    101           sides = sides_df,
    102           angles = angles_df,
    103           summary = summary_df,
    104           n = n
    105         ))
    106       }
    107       # ============================================
    108       # FUNCTION: Plot convex polygon
    109       # ============================================
    110
    111       plot_convex_polygon <- function(results) {
    112         n <- results$n
    113         vertices <- results$vertices
    114         plot_data <- rbind(vertices, vertices[1,])
    115
    116         # Create side labels
    117         side_labels <- data.frame(
    118           x = numeric(n),
    119           y = numeric(n),
    120           label = character(n)
    121         )
    122
    123         for (i in 1:n) {
    124           if (i < n) {
    125             side_labels$x[i] <- (vertices$x[i] + vertices$x[i+1]) / 2
    126             side_labels$y[i] <- (vertices$y[i] + vertices$y[i+1]) / 2
    127           } else {
    128             side_labels$x[i] <- (vertices$x[n] + vertices$x[1]) / 2
    129             side_labels$y[i] <- (vertices$y[n] + vertices$y[1]) / 2
    130           }
    131           side_labels$label[i] <- paste0("s", i, "=", round(results$sides$length[i], 1))
    132         }
    133
    134         # Determine polygon name
    135         polygon_names <- c("Triangle", "Quadrilateral", "Pentagon", "Hexagon",
    136                            "Heptagon", "Octagon", "Nonagon", "Decagon")
    137         polygon_name <- ifelse(n <= 8, polygon_names[n-2], paste0(n, "-gon"))
    138
    139         # Create plot
    140         p <- ggplot() +
    141           geom_polygon(data = plot_data, aes(x = x, y = y),
    142                        fill = "lightblue", color = "blue", alpha = 0.3, size = 1) +
    143           geom_point(data = vertices, aes(x = x, y = y), color = "red", size = 4) +
    144           geom_text(data = vertices, aes(x = x, y = y, label = paste0("V", vertex)),
    145                     hjust = -0.3, vjust = -0.3, size = 5, fontface = "bold") +
    146           geom_text(data = side_labels, aes(x = x, y = y, label = label),
    147                     size = 3.5, color = "darkgreen") +
    148           coord_equal() +
    149           theme_minimal() +
    150           labs(title = paste("Custom", polygon_name),
    151                subtitle = paste(n, "vertices - side lengths (green) and angles (purple)"),
    152                x = "X coordinate", y = "Y coordinate") +
    153           theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    154                 plot.subtitle = element_text(hjust = 0.5, size = 12))
    155
    156         # Add angle labels
    157         for (i in 1:n) {
    158           p <- p + annotate("text",
    159                             x = vertices$x[i] * 1.15,
    160                             y = vertices$y[i] * 1.15,
    161                             label = paste0(round(results$angles$angle_degrees[i], 1), "Â°"),
    162                             size = 3.5, color = "purple", fontface = "bold")
    163         }
    164
    165         return(p)
    166       }
    167
    168
    169       # ============================================
    170       # RUN ANALYSIS
    171       # ============================================
    172
    173       cat("\n?? INPUT DATAFRAME: Polygon Vertices")
    174       cat("\n", paste(rep("-", 40), collapse = ""), "\n")
    175       print(custom_polygon)
    176
    177       # Analyze the polygon
    178       results <- analyze_convex_polygon(custom_polygon)
    179
    180       # Display results
    181       cat("\n?? OUTPUT DATAFRAME 1: Side Lengths")
    182       cat("\n", paste(rep("-", 40), collapse = ""), "\n")
    183       print(results$sides)
    184
    185       cat("\n?? OUTPUT DATAFRAME 2: Interior Angles")
    186       cat("\n", paste(rep("-", 40), collapse = ""), "\n")
    187       print(results$angles)
    188
    189       cat("\n?? OUTPUT DATAFRAME 3: Summary Statistics")
    190       cat("\n", paste(rep("-", 40), collapse = ""), "\n")
    191       print(results$summary)
    192
    193       # Verification
    194       cat("\n? VERIFICATION")
    195       cat("\n", paste(rep("-", 40), collapse = ""), "\n")
    196       cat("Sum of angles:", round(sum(results$angles$angle_degrees), 2), "Â°")
    197       cat("\nExpected sum:", (results$n - 2) * 180, "Â°")
    198       cat("\nDifference:", abs(round(sum(results$angles$angle_degrees) - (results$n - 2) * 180, 10)), "Â°")
    199       cat("\nPolygon is convex: YES (by construction)")
    200
    201       # ============================================
    202       # VISUALIZATION - Save to PNG file
    203       # ============================================
    204
    205       cat("\n\n>>> GENERATING PLOT...\n")
    206
    207       # Create the plot object using the results object (single argument)
    208       my_plot <- plot_convex_polygon(results)
    209
    210       # Save to PNG file
    211       png_file <- "d:/png/custom_polygon.png"
    212       png(png_file, width = 800, height = 600, units = "px", res = 100)
    213       print(my_plot)
    214       dev.off()
    215
    216
    217       # ============================================
    218       # EXPORTED DATAFRAMES
    219       # ============================================
    220
    221       sides    <- results$sides
    222       angles   <- results$angles
    223       summary  <- results$summary
    224
    225       props <- sqldf('
    226         select
    227             l.vertex
    228            ,l.x
    229            ,l.y
    230            ,c.from_vertex
    231            ,c.to_vertex
    232            ,c.length
    233            ,r.angle_degrees as angles
    234         from
    235            custom_polygon as l
    236            left join sides  as c on l.vertex = c.side
    237            left join angles as r on l.vertex = r.vertex
    238         ')
    239       endsubmit;

    NOTE: Submitting statements to R:

    > library(sqldf)
    Loading required package: gsubfn
    Loading required package: proto
    Loading required package: RSQLite
    > options(sqldf.dll = "d:/dll/sqlean.dll")
    >
    > # ============================================
    > # CUSTOM CONVEX POLYGON ANALYZER
    > # ============================================
    >
    > # Load required library
    > library(ggplot2)
    >
    > # ============================================
    > # FUNCTION: Analyze any convex polygon
    > # ============================================
    >
    > analyze_convex_polygon <- function(polygon_df) {
    +   n <- nrow(polygon_df)
    +   vertices <- as.matrix(polygon_df[, c("x", "y")])
    +   vertices_cyclic <- rbind(vertices, vertices[1,])
    +
    +   # Calculate side lengths
    +   side_lengths <- numeric(n)
    +   for (i in 1:n) {
    +     side_vector <- vertices_cyclic[i+1,] - vertices_cyclic[i,]
    +     side_lengths[i] <- sqrt(sum(side_vector^2))
    +   }
    +
    +   # Calculate interior angles
    +   interior_angles <- numeric(n)
    +   for (i in 1:n) {
    +     prev_idx <- ifelse(i == 1, n, i-1)
    +     next_idx <- ifelse(i == n, 1, i+1)
    +     v1 <- vertices[prev_idx,] - vertices[i,]
    +     v2 <- vertices[next_idx,] - vertices[i,]
    +     cos_angle <- sum(v1 * v2) / (sqrt(sum(v1^2)) * sqrt(sum(v2^2)))
    +     cos_angle <- max(-1, min(1, cos_angle))
    +     interior_angles[i] <- acos(cos_angle) * 180 / pi
    +   }
    +
    +   # Calculate perimeter and area
    +   perimeter <- sum(side_lengths)
    +   area <- 0.5 * abs(sum(vertices_cyclic[1:n,1] * vertices_cyclic[2:(n+1),2] -
    +                          vertices_cyclic[2:(n+1),1] * vertices_cyclic[1:n,2]))
    +
    +   # Create output dataframes
    +   sides_df <- data.frame(
    +     side = 1:n,
    +     from_vertex = 1:n,
    +     to_vertex = c(2:n, 1),
    +     length = round(side_lengths, 4)
    +   )
    +
    +   angles_df <- data.frame(
    +     vertex = 1:n,
    +     angle_degrees = round(interior_angles, 2)
    +   )
    +
    +   summary_df <- data.frame(
    +     metric = c("Number of vertices", "Perimeter", "Area", "Sum of angles"),
    +     value = c(n, round(perimeter, 4), round(area, 4), round(sum(interior_angles), 2)),
    +     expected = c(NA, NA, NA, (n-2)*180),
    +     units = c("count", "units", "sq units", "degrees")
    +   )
    +
    +   return(list(
    +     vertices = polygon_df,
    +     sides = sides_df,
    +     angles = angles_df,
    +     summary = summary_df,
    +     n = n
    +   ))
    + }
    > # ============================================
    > # FUNCTION: Plot convex polygon
    > # ============================================
    >
    > plot_convex_polygon <- function(results) {
    +   n <- results$n
    +   vertices <- results$vertices
    +   plot_data <- rbind(vertices, vertices[1,])
    +
    +   # Create side labels
    +   side_labels <- data.frame(
    +     x = numeric(n),
    +     y = numeric(n),
    +     label = character(n)
    +   )
    +
    +   for (i in 1:n) {
    +     if (i < n) {
    +       side_labels$x[i] <- (vertices$x[i] + vertices$x[i+1]) / 2
    +       side_labels$y[i] <- (vertices$y[i] + vertices$y[i+1]) / 2
    +     } else {
    +       side_labels$x[i] <- (vertices$x[n] + vertices$x[1]) / 2
    +       side_labels$y[i] <- (vertices$y[n] + vertices$y[1]) / 2
    +     }
    +     side_labels$label[i] <- paste0("s", i, "=", round(results$sides$length[i], 1))
    +   }
    +
    +   # Determine polygon name
    +   polygon_names <- c("Triangle", "Quadrilateral", "Pentagon", "Hexagon",
    +                      "Heptagon", "Octagon", "Nonagon", "Decagon")
    +   polygon_name <- ifelse(n <= 8, polygon_names[n-2], paste0(n, "-gon"))
    +
    +   # Create plot
    +   p <- ggplot() +
    +     geom_polygon(data = plot_data, aes(x = x, y = y),
    +                  fill = "lightblue", color = "blue", alpha = 0.3, size = 1) +
    +     geom_point(data = vertices, aes(x = x, y = y), color = "red", size = 4) +
    +     geom_text(data = vertices, aes(x = x, y = y, label = paste0("V", vertex)),
    +               hjust = -0.3, vjust = -0.3, size = 5, fontface = "bold") +
    +     geom_text(data = side_labels, aes(x = x, y = y, label = label),
    +               size = 3.5, color = "darkgreen") +
    +     coord_equal() +
    +     theme_minimal() +
    +     labs(title = paste("Custom", polygon_name),
    +          subtitle = paste(n, "vertices - side lengths (green) and angles (purple)"),
    +          x = "X coordinate", y = "Y coordinate") +
    +     theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    +           plot.subtitle = element_text(hjust = 0.5, size = 12))
    +
    +   # Add angle labels
    +   for (i in 1:n) {
    +     p <- p + annotate("text",
    +                       x = vertices$x[i] * 1.15,
    +                       y = vertices$y[i] * 1.15,
    +                       label = paste0(round(results$angles$angle_degrees[i], 1), "Â°"),
    +                       size = 3.5, color = "purple", fontface = "bold")
    +   }
    +
    +   return(p)
    + }
    >
    >
    > # ============================================
    > # RUN ANALYSIS
    > # ============================================
    >
    > cat("\n?? INPUT DATAFRAME: Polygon Vertices")
    > print(custom_polygon)
    >
    > # Analyze the polygon
    > results <- analyze_convex_polygon(custom_polygon)
    >
    > # Display results
    > cat("\n?? OUTPUT DATAFRAME 1: Side Lengths")
    > print(results$sides)
    >
    > cat("\n?? OUTPUT DATAFRAME 2: Interior Angles")
    > print(results$angles)
    >
    > cat("\n?? OUTPUT DATAFRAME 3: Summary Statistics")
    > print(results$summary)
    >
    > # Verification
    > cat("\n? VERIFICATION")
    > cat("Sum of angles:", round(sum(results$angles$angle_degrees), 2), "Â°")
    > # ============================================
    > # VISUALIZATION - Save to PNG file
    > # ============================================
    >
    > cat("\n\n>>> GENERATING PLOT...\n")
    >>> GENERATING PLOT...
    >
    > # Create the plot object using the results object (single argument)
    > my_plot <- plot_convex_polygon(results)
    Warning message:
    Using `size` aesthetic for lines was deprecated in ggplot2 3.4.0.
    i Please use `linewidth` instead.
    >
    > # Save to PNG file
    > png_file <- "d:/png/custom_polygon.png"
    > png(png_file, width = 800, height = 600, units = "px", res = 100)
    > print(my_plot)
    > dev.off()
    >
    >
    > # ============================================
    > # EXPORTED DATAFRAMES
    > # ============================================
    >
    > sides    <- results$sides
    > angles   <- results$angles
    > summary  <- results$summary
    >
    > props <- sqldf('
    +   select
    +       l.vertex
    +      ,l.x
    +      ,l.y
    +      ,c.from_vertex
    +      ,c.to_vertex
    +      ,c.length
    +      ,r.angle_degrees as angles
    +   from
    +      custom_polygon as l
    +      left join sides  as c on l.vertex = c.side
    +      left join angles as r on l.vertex = r.vertex
    +   ')

    NOTE: Processing of R statements complete

    2                                                                                                                         Altair SLC


    240
    241       import r=props    data=workx.props   ;
    NOTE: Creating data set 'WORKX.props' from R data frame 'props'
    NOTE: Data set "WORKX.props" has 5 observation(s) and 7 variable(s)

    242       import r=summary  data=workx.summary ;
    NOTE: Creating data set 'WORKX.summary' from R data frame 'summary'
    NOTE: Data set "WORKX.summary" has 4 observation(s) and 4 variable(s)

    243       run;
    NOTE: Procedure r step took :
          real time : 3.386
          cpu time  : 0.015


    244
    245       proc print data=workx.summary(drop=expected) split='_';
    246       run;
    NOTE: 4 observations were read from "WORKX.summary"
    NOTE: Procedure print step took :
          real time : 0.000
          cpu time  : 0.000


    247       proc print data=workx.props split='_';
    248       run;
    NOTE: 5 observations were read from "WORKX.props"
    NOTE: Procedure print step took :
          real time : 0.016
          cpu time  : 0.000
    /*              _
      ___ _ __   __| |
     / _ \ `_ \ / _` |
    |  __/ | | | (_| |
     \___|_| |_|\__,_|

    */
