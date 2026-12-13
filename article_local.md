% =============================================================================
% Data Visualization 2026/27 - Project Development (PD) article - Group F
% IEEE conference format, max 6 pages (references included in the count unless
% the professor says otherwise).
%
% How this skeleton works
%   - Each section has a blue "To write" box with the topics to cover.
%     Write the text above or below it, then delete the box.
%   - Set \showtopicsfalse (line ~35) to hide every box and see the real page count.
%   - Figures are read from the project's fig/ folder (../../fig/). A figure that
%     does not exist yet is drawn as a grey placeholder, so the file always compiles.
%   - [TODO: ...] in red marks a number or fact that still has to be checked.
%
% Compile: pdflatex -> bibtex -> pdflatex -> pdflatex (or latexmk -pdf).
% In Overleaf: upload this folder AND the figures, then fix \graphicspath.
% =============================================================================
\documentclass[conference]{IEEEtran}

\usepackage[utf8]{inputenc}
\usepackage[T1]{fontenc}
\usepackage{graphicx}
\usepackage{booktabs}
\usepackage{xcolor}
\usepackage[hyphens]{url}  % hyphens: long URLs may also break after a hyphen
\Urlmuskip=0mu plus 1mu  % URLs may stretch, so long ones leave no big gaps between words
\usepackage{cite}
\usepackage{subcaption}
\usepackage{comment}
\usepackage{siunitx}
\sisetup{group-separator={,}, group-minimum-digits=4}

% Figure that falls back to a placeholder box when the file does not exist yet
\newcommand{\figfile}[2]{%
  \IfFileExists{#1}{\includegraphics[width=#2]{#1}}{%
    \fbox{\parbox[c][0.45#2][c]{0.95#2}{\centering\footnotesize\textcolor{gray}{Figure to do:\\\texttt{\detokenize{#1}}}}}}}
% ---------- Writing aids (remove before submitting) ----------
\newif\ifshowtopics
\showtopicstrue            % \showtopicsfalse hides all "To write" boxes

\definecolor{topicblue}{HTML}{1F4E79}
\ifshowtopics
  \newenvironment{topics}{\par\smallskip\color{topicblue}\footnotesize\noindent\textbf{To write:}\begin{itemize}\setlength\itemsep{0pt}\setlength\parskip{0pt}}{\end{itemize}\smallskip}
\else
  \excludecomment{topics}
\fi
\newcommand{\todo}[1]{\textcolor{red}{[TODO: #1]}}


\begin{document}

% ---------- Title ----------
% Alternatives:
%   "Spike Hours on New York City Public Transport: Who Becomes a Victim, When, and Where"
%   "Not Where It Is Busy, but When It Is Anomalous: Victims on NYC Public Transport"
\title{When the School Bell Rings:\\Spike Hours for Victims on New York City Public Transport}

\author{
\IEEEauthorblockN{Alejandro Gonçalves, Beatriz Pereira, Matilde Morais, Rafael Pacheco}
\IEEEauthorblockA{\textit{Group F, MSc in Data Science, Data Visualization 2026/27}\\
\textit{Faculty of Sciences, University of Porto (FCUP)}\\
Porto, Portugal\\
up202205564@up.pt, up202304769@up.pt, up202304849@up.pt, up202206258@up.pt}
}

\maketitle

% =============================================================================
\begin{abstract}
The New York City Police Department (NYPD) recorded 3,386,974 complaints
between January 2020 and June 2026. For the Mayor and the NYPD chief, we look
for the hours when public transport puts victims at risk, the victims most
exposed, and the stations involved. We treat complaint times of midnight, one
minute past midnight and noon as unknown, and we show that the undocumented
victim code L marks police officers. We build a calendar of NYC public school
days and join it to every date. We call an hour a spike hour when the share of victims under 18 on class
days reaches 1.5 times its value on days without classes, together with the slope of the curve, and we match
complaints to MTA subway stations to count victims per rider. Spike hours run from 6h to 9h and from 13h to 17h. On class days, victims under 18 make up 25\% of all victims at 7h and 31\% at 15h, against 3\% and 7\% on days without classes. In all six school years,
the share on class days is about three times the share on weekdays without
classes, or more. At spike hours, fare evasion (27\% of complaints, against
19\%) and harassment grow the most, and young victims shift from Manhattan, which has the most crime but fewer minors, to Brooklyn and Queens. Per rider, Broadway Junction leads with 22.1
victims at spike hours per million riders. We deliver the results in an
interactive Shiny dashboard that uses the diagram of the analysis as its menu.
\end{abstract}

\begin{IEEEkeywords}
data visualization, public transport safety, NYPD complaints, school calendar, interactive dashboard
\end{IEEEkeywords}

% =============================================================================
\section{Introduction}
We study the victims of crimes on New York City public transport, identifying most affected age groups, most problematic hours, and how school days
differ from days without classes. Our source is the NYPD Complaint Data, with
3,386,974 complaints reported from January 2020 to June 2026.

The Mayor and the NYPD can use these reports to decide when to reinforce
patrols on the network, where to send them and which offences to target. The NYPD already ties teenagers on the subway to the school day. Its Chief of
Transit, Joseph Gulotta, says teenagers ride on top of subway cars ``before
school and after school''~\cite{amny_surfing}. Our findings support the teenager victimhood claim at these same hours.

This hypothesis was discovered incrementally. 
We cleaned the data and repaired the hour
of occurrence. Conclusions on counts by borough and by hour held no surprise, as places and
hours with more people also had more complaints. The share of victims under 18
breaks this pattern - a share does not grow with the crowd, yet on public
transport it peaked at 7h and 15h, at the start and the end of the school day.
We then proposed four hypotheses, and two of them, on school commutes and on
subway complaints, led us to public transport. We built a NYC public school
calendar and joined it to every complaint, matched complaints to MTA subway
stations to count victims per rider, turned the key figures into interactive
plotly charts and gathered them in a Shiny dashboard.

We make the following five contributions:
\begin{itemize}
  \item Decode the undocumented victim code L as police officers
        (Section~\ref{sec:lcode}). (Started our second
        hypothesis, H2).
    \item Set the hour to unknown for complaints recorded at 00h00, 00h01 and 12h, times that appear 24 to 100 times more often than the minutes around them (Section~\ref{sec:hours}).
  \item Compile a NYC public school calendar from the 2019/20 to the 2025/26 school year, with a source for every date, and join it to each complaint.
  \item Match complaints to MTA station complexes by their coordinates and
        count victims per million riders (Section~\ref{sec:mta}).
  \item Build a dashboard whose menu is a layered (Sugiyama) diagram of the analysis (Section~\ref{sec:dashboard}).
\end{itemize}


% =============================================================================
\section{Data and Preparation}\label{sec:data}

\subsection{The dataset}
We use the NYPD Complaint Data, which NYC Open Data publishes as two datasets,
Historic~\cite{nypd_hist} for 2020 to 2025 and Current Year To
Date~\cite{nypd_ytd} for 2026. Our extract joins both and keeps the complaints
reported from 1 January 2020 to 30 June 2026, with \num{3386974} rows and 39
columns. Each row is one reported complaint, so a complaint with two victims
counts once, and offences that nobody reported never appear. Every complaint
carries two dates, the day someone reported it and the day it occurred. For
\num{16630} rows the occurrence date falls before 2020, a mix of late reports
and impossible years such as 1015 or 1900.

\subsection{Gaps and oddities}
The checks in \texttt{docs/data\_quality.txt} found several gaps and
oddities, but no repeated complaint numbers. Some text fields hold the literal
value ``(null)'', which we turned into NA, and a few age groups hold values
outside the valid list, such as 1022 or negative numbers, which also became
NA. Seventeen complaints were reported before they occurred, and 33 end
before they start. The victim age group is UNKNOWN in \num{1009659} rows, and
in 94\% of them the victim is a business or the State and not a person
(Section~\ref{sec:lcode}), so our age analyses keep only the five known
groups. Coordinates are missing in 28 rows and set to (0,0) in 18 more.
Another \num{2568} complaints, 146 of them on public transport, share one
default point in front of the station house of precinct 115. This point lies
about 900 m from the nearest subway station, so our station match leaves
these complaints out, and we drop the point from the density map. We removed
no rows. Each analysis filters what it needs and says so.

\subsection{An undocumented victim code: L}\label{sec:lcode}
The data dictionary lists five codes for the sex of the victim, F and M for
people, U for unknown, D for a business and E for the People of the State of
New York. A sixth code, L, appears in \num{14771} complaints, and the
dictionary does not mention it. We worked out its meaning in three steps
(Table~\ref{tab:vicsex}).

First, only 11.7\% of L victims have an unknown age, close to F and M and far
from D and E, where 99\% do. L victims are people. Second, their offences
differ from those of other people. Felony assault makes up 54\% of L
complaints, followed by miscellaneous penal law and offences against public
administration, and thefts barely appear, while harassment and larceny lead
for F and M. Third, the detailed descriptions confirm it. ASSAULT
POLICE/PEACE OFFICER accounts for \num{7718} L complaints (52\%), followed by
reckless endangerment and resisting arrest. L marks police and peace officers
as victims.

We built our second hypothesis, on assaults on officers, from this finding
(Section~\ref{sec:hyp}). Without it, an analysis would either mix these
complaints with civilian victims or drop them as an unknown code. The code
appears only from 2022. No assault on an officer carries it in 2020 or 2021,
44\% do in 2022, and about 80\% do from 2023 to 2025. For this reason, our
second hypothesis finds these assaults by their description, ASSAULT
POLICE/PEACE OFFICER, and not by the code.

\begin{table}[t]
\centering
\caption{Victim sex codes and the evidence that L marks police officers.}
\label{tab:vicsex}
\footnotesize
\begin{tabular}{@{}lrrll@{}}
\toprule
Code & Complaints & Age unknown & Top offence & Meaning \\
\midrule
F & \num{1270658} & 2.0\%  & Harassment 2    & Female \\
M & \num{1146794} & 2.9\%  & Harassment 2    & Male \\
D & \num{529374}  & 99.1\% & Petit larceny   & Business \\
E & \num{425375}  & 99.9\% & Dangerous drugs & State of NY \\
L & \num{14771}   & 11.7\% & Felony assault  & \textbf{Police officer} \\
\bottomrule
\end{tabular}
\end{table}


\subsection{Round hours used as ``unknown''}\label{sec:hours}
Some exact minutes appear far more often than the minutes around them,
between 24 and 100 times more (Table~\ref{tab:heaping}). When nobody knows
the time of an offence, the officer who records it most likely writes a
conventional one. The data dictionary warns about 00h00 and 12h00, and we
found two more, 00h01 and 15h00.

We set the hour to unknown for 00h00, 00h01 and 12h00 and kept the rows. We
added 00h01 after a first test. With it, subway felonies showed a false peak
at midnight, with 6.5\% of them at 0h.

We treated 15h00 differently. It also appears far more often than the
minutes around it, but so does every round hour of the afternoon. From 13h00
to 17h00, each round hour holds between \num{46616} and \num{63413}
complaints, with 15h00 at the top. This pattern suggests that officers round
the time to the nearest hour when the victim gives an approximate time, so
we kept 15h00 in its own hour and did not treat it as unknown. Dropping it
would also penalise 15h alone, since 16h and the other hours keep their round
times. Without 15h00, the share of victims at 15h falls from 7.1\% to 5.8\%,
below 16h (6.9\%). Our main measure, the share of victims under 18 at 15h,
moves only from 20.4\% to 19.5\% and stays the highest of the afternoon.

We also tried to bin each hour around its centre, with 15h running from 14h30
to 15h30. We kept the hour of the file instead, because the MTA counts riders
by the same clock hour (Section~\ref{sec:mta}).

\begin{table}[t]
\centering
\caption{Complaints at exact minutes around midnight, noon and 3~pm.}
\label{tab:heaping}
\begin{tabular}{@{}lrlr@{}}
\toprule
Time & Complaints & Time & Complaints \\
\midrule
00:00:00 & \num{40142} & 14:59:00 & \num{753} \\
00:01:00 & \num{23328} & 15:00:00 & \num{63413} \\
11:59:00 & \num{764}   & 15:01:00 & \num{1132} \\
12:00:00 & \num{76513} & 23:59:00 & \num{965} \\
12:01:00 & \num{819}   &          &  \\
\bottomrule
\end{tabular}
\end{table}

\subsection{Public transport and the school calendar}
We define public transport by the type of premises. A complaint belongs to it
when its premises type contains TRANSIT or starts with BUS, which covers the
subway and the bus network. We keep the complaints that were reported and
occurred between 1 January 2020 and 31 December 2025, which leaves out the
first half of 2026 and gives \num{119988} complaints. The victim analyses also
need a person of known age and a known hour, which leaves \num{46025} victims,
\num{3745} of them under 18.

The complaint data do not say whether schools were open on a given day, so we
built a calendar of NYC public schools for the school years 2019/20 to
2025/26~\cite{nycps_calendar}. It holds 86 periods, each with its start, end,
type and source. For 80 of them the source is an official NYC Public Schools
page. For six dates of 2019/20, including the closure of March 2020, we
relied on news reports and guides for parents.

We joined and labeled the calendar to every date. Class days
are the regular weekdays of the school year. Holiday or recess covers the
weekdays without classes inside the school year, including two remote days.
Summer break covers the weekdays between the last and the first day of
school. COVID covers the weekdays from 16 March 2020, when school buildings
closed, to 12 September 2021, the day before the full return to classrooms.
Saturdays and Sundays outside that period are weekends. We left out weekends of the COVID period and nine
partial days (only some grades stayed home).

From 2020 to 2025 the calendar holds 819 class days, 470 weekend days, 390
COVID weekdays, 202 summer weekdays and 146 weekdays of holiday or recess.
Each label covers a different number of days, so when we compare kinds of
day we use shares or counts per day and not totals.

\subsection{MTA ridership and the station match}\label{sec:mta}
A ranking of stations by complaints would mostly show which stations carry
the most passengers. To compare stations fairly, we divide victims by riders,
taken from the MTA Subway Hourly Ridership data~\cite{mta_2020,mta_2025}.
These data count paid entries per station complex and hour, for the subway
only. The data.ny.gov server answered ``408 Request Timeout'' even for a
single month, so our script (\texttt{04\_download\_mta.R}) requests seven days
at a time and splits a request into single days when it still fails. We then
sum the riders by station complex, year, weekday and hour.

The NYPD and the MTA share no station code and spell station names
differently. The NYPD name ``125 STREET'', for instance, covers two stations,
in precincts 25 and 26. We link each subway complaint to the nearest MTA station complex by
straight-line distance (haversine formula), when that complex lies within
300 m.
Large stations have entrances several blocks apart, so a shorter limit would
lose complaints, while 300 m rarely reaches the next station. With this limit we linked 95.1\% of the complaint locations. We leave out stations with fewer
than 20 victims at spike hours, because with few victims one complaint moves
the rate a lot. With 2 victims, one more raises the rate by 50\%, and with 20
victims by 5\%.

% =============================================================================
\section{From Exploration to the Question}\label{sec:eda}

Our first plots were simple complaint counts. Brooklyn and Manhattan lead the boroughs, and across the day
complaints climb from a low at 5h to a plateau between 15h and 18h. Both
patterns follow the crowd. A borough or an hour with more people also has
more complaints, so these counts mostly measure where and when people are.

However, in public transport, 8.1\% of victims
are under 18 over the whole day (\num{3745} of \num{46025}), but the share
jumps to about 15\% at 7h and to 20.4\% at 15h (Fig.~\ref{fig:trigger}). A share
does not grow with the number of riders, since more riders also bring more
adult victims. The two peaks sit at the start and the end of the school day. This pattern gave us our question.

\begin{figure}[t]
\centering
\figfile{figs/1_1_underage_percentage.png}{0.8\columnwidth}
\caption{Share of victims under 18 on public transport by hour, 2020 to
2025. It peaks at 7h and 15h, the start and the end of the school day.}
\label{fig:trigger}
\end{figure}

To test it, we compare class days with days without classes, which join
weekends, holidays and recesses, and the summer break. We call an hour a
spike hour when the share of victims under 18 on class days reaches at least 1.5
times the share on days without classes at the same hour. On class days this
share reaches 25.3\% at 7h and 31.1\% at 15h, against thresholds of 4.6\% and
10.2\%. The hours from 6h to 9h and from 14h to 17h pass the rule. We also
look at the slope of the curve, so each window runs from the hour where the
climb starts to the hour where the fall ends. For this reason we include 13h,
which stays below the rule (8.0\% against 10.4\%) but starts the afternoon
climb, from 6.0\% at 12h to 27.8\% at 14h. Our spike hours run from 6h to 9h
and from 13h to 17h.

We reached this question through four initial hypotheses, on night crime, on
assaults on officers, on young victims travelling to and from school, and on
subway complaints. The hypothesis on young victims became the thread of this
paper, because it explains the anomaly above. The others failed or became supporting results (Table~\ref{tab:hyp}).

% =============================================================================
\section{Hypotheses and Results}\label{sec:hyp}
Each hypothesis fixes, before the test, a criterion the data can refute
(Table~\ref{tab:hyp}). We report the results as three answers, when, what
and where, followed by the hypotheses we discarded.

\begin{table}[t]
\centering
\caption{Hypotheses, criteria and verdicts.}
\label{tab:hyp}
\footnotesize
\begin{tabular}{@{}l p{0.30\columnwidth} p{0.30\columnwidth} p{0.20\columnwidth}@{}}
\toprule
ID & Hypothesis & Criterion & Verdict \\
\midrule
H3  & On class days, the share of victims under 18 at 7h and 15h is higher
    & Above 1.5 times the share on weekdays without classes, in at least 5 of 6 school years
    & Supported in all 6 school years \\
H2  & Assaults on officers concentrate in the same precincts
    & Ratio of at least 1.5, in at least 5 of 6 years
    & Supported, precincts 5, 6 and 84 \\
H4a & The rise in subway complaints comes from fare evasion and transit rules
    & Over 50\% of the rise
    & Supported, 63\% of the rise \\
H4b & A ranking by total complaints misses stations with many felonies
    & Stations of the felony top 15 missing from the total top 15
    & Partly supported, 5 of 15 stations missed \\
H1  & Most felony assaults and grand larcenies in the Bronx occur at night
    & Night share (21h00 to 4h59) above 50\% for each offence, in at least 5 of 6 years
    & Refuted in all 6 years \\
\bottomrule
\end{tabular}
\end{table}

\subsection{When: 7h and 15h on class days}
Class days clear the 1.5 line at both school peaks (Fig.~\ref{fig:p3}), and
H3 holds in every school year. In each one, victims under 18 make up 22\% to
34\% of all victims at 7h and 15h on class days, against 5\% to 8\% on
weekdays without classes. Even the lowest ratio, about three times in
2024/25 and 2025/26, doubles the criterion of 1.5. The peaks hold in counts
too: per 100 class days, 32 victims under 18 appear at 7h and 71 at 15h,
against 3 and 8 per 100 weekdays without classes. The weak side is the
baseline, since without classes each school year has only 1 to 10 young
victims at these hours, and the partial years 2019/20 and 2025/26 rest on 1
and 2.

The two peaks differ. For all ages, class days pass the rule at 7h, 8h and
15h when the five age groups are averaged, and only at 7h and 8h when each
group is weighted by its share of victims. The morning peak reaches every
age, while the afternoon peak belongs to students. Weekends, holidays, the
summer break and the COVID closure show neither peak, and in the weekday
view of the dashboard victims of all ages peak at 8h and 15h from Monday to
Friday, while weekend victims shift to the night.

\begin{figure}[t]
\centering
\figfile{figs/2_school_days_hover.png}{\columnwidth}
\caption{Share of victims under 18 on public transport by hour, on class
days and on weekends, 2020 to 2025, with the hover. The dashed line marks
1.5 times the share on days without classes, and the shaded bands are the
spike hours.}
\label{fig:p3}
\end{figure}

\subsection{What: fare evasion and harassment}
Two offences grow the most at spike hours (Fig.~\ref{fig:what}). Fare
evasion rises from 19.3\% of all complaints at other hours to 27.2\%, the
largest gain of any offence, and both kinds of harassment also gain share.
Among offences with a person as victim, harassment, sexual abuse and
assault~3 grow, while petit larceny and the more serious assaults shrink
(dashboard, P7). Fare evasion complaints also reflect police checks, as
tickets on subways and buses, mostly for fare evasion, rose 80\% in early
2023 during a crackdown~\cite{amny_fare}.

Severity shifts accordingly. Compared with other hours, spike hours bring
more violations (from 18.0\% to 23.1\% of complaints) and misdemeanors (from
42.0\% to 44.2\%), and fewer felonies (from 40.0\% to 32.7\%)
(Fig.~\ref{fig:severity}). Felonies do not vanish, as the spike hours cover 37.5\% of the day and
hold 41.7\% of them (\num{7013} of \num{16833}).

\begin{figure}[t]
\centering
\figfile{figs/p7_1_top_offences_all.png}{\columnwidth}
\caption{The six most common offences on public transport, as a share of
all complaints at spike hours and at other hours, 2020 to 2025. Fare
evasion and harassment gain the most.}
\label{fig:what}
\end{figure}

\begin{figure}[t]
\centering
\figfile{figs/p6_severity_spike_hours.png}{0.65\columnwidth}
\caption{Level of offence of victims on public transport, at spike hours
and at other hours, 2020 to 2025.}
\label{fig:severity}
\end{figure}

\subsection{Where: Brooklyn and Queens, with Manhattan as the exception}
Manhattan has the most crime but proportionally few young victims. On class
days at other hours, it holds 44.2\% of all victims on public transport but
only 28.2\% of those under 18, and at spike hours both shares fall, to
39.5\% and 22.1\%. The young victims move to Brooklyn, which rises to
31.8\%, and to Queens, which rises to 22.0\% (Fig.~\ref{fig:where}).

Station counts point back to Midtown. Grand Central (171 victims at spike
hours) and Times Square (149) lead, and Precinct 14, which covers both,
holds 985 victims, more than twice the next precinct (dashboard, P8 and
P10). These stations lead because millions of riders pass through them. Per
rider, the ranking changes (Fig.~\ref{fig:stations}). Broadway Junction in Brooklyn
leads with 22.1 victims at spike hours per million riders, ahead of Franklin
Street in Lower Manhattan (12.5) and 149 Street/Grand Concourse in the Bronx
(11.2), while Grand Central and Times Square leave the top ten.

\begin{figure*}[t]
\centering
\begin{subfigure}{0.4\textwidth}
\centering
\figfile{figs/1_boroughs.png}{\linewidth}
\caption{All victims}
\end{subfigure}\hspace{0.05\textwidth}
\begin{subfigure}{0.4\textwidth}
\centering
\figfile{figs/1_1_boroughs_under18.png}{\linewidth}
\caption{Victims under 18}
\end{subfigure}
\caption{Share of victims on public transport in each borough, at spike
hours and at other hours, on class days, 2020 to 2025. Manhattan holds the
most victims but few of those under 18, while Brooklyn and Queens gain
young victims at spike hours.}
\label{fig:where}
\end{figure*}

\begin{figure}[t]
\centering
\figfile{figs/4_stations_per_rider.png}{\columnwidth}
\caption{Subway stations with the most victims at spike hours per million
riders, class days, 2020 to 2025, among stations with at least 20 victims.}
\label{fig:stations}
\end{figure}

\subsection{What we discarded, and why}
Our first H1, that reported crime is not random, set no threshold the data
could contradict, so we split it. H1.1, that most felony assaults and grand
larcenies in the Bronx occur at night (21h00 to 4h59), was refuted, with
night shares of at most 38.5\% and 25.8\%. H1.2, that over a third of petit
larcenies in Manhattan and the Bronx occur from 15h00 to 18h59, was also
refuted, never passing 29.0\%. The first H2 asked whether adults use
children in drug crimes, which the data never record, and only 481 of
\num{73125} drug suspects of known age were under 18. Its second version,
comparing suspects under 18 across boroughs, led to the same decisions as
for adults. The first H3 relied on commutes, which the data do not record
either, so we used class days instead. The figures are in
\texttt{fig/02\_exploration}.

% =============================================================================
\section{On the Map}\label{sec:map}
Fig.~\ref{fig:map} places the \num{2114} victims under 18 at the spike hours
of class days, without the complaints that lack coordinates or sit at the
default point of precinct 115 (Section~\ref{sec:data}). They form a network,
not a hotspot. Young victims follow the subway lines and bus routes through
every borough, and about 40\% of them were on a bus, at a bus stop or at a
bus terminal.

The darker spots are transfer points. The 125 Street station in East Harlem
holds the most, 13 victims in six years. Jay Street/Borough Hall and
Atlantic Avenue in Downtown Brooklyn, the Eastern Parkway stations, Broadway
Junction and the St.~George ferry terminal on Staten Island follow with 9 or
10 each. Patrols at these hours must therefore cover lines and transfer
points, not a few central stations.

\begin{figure}[t]
\centering
\figfile{figs/5_density_map.png}{\columnwidth}
\caption{Density of victims under 18 on public transport at the spike hours
of class days, 2020 to 2025. Darker means more victims. Map tiles from
Esri.}
\label{fig:map}
\end{figure}

\section{Interactive Figures}\label{sec:interactive}
Our plotly figures show what static plots cannot. The hourly share of
victims under 18 opens with class days and weekends only, and a click on the
legend adds holidays, summer or COVID, so the reader compares two kinds of
day at a time. The hover gives the number of victims behind each share, as
in Fig.~\ref{fig:p3}, which reveals where a high share rests on few
victims. The same figure for all ages shows that the afternoon peak belongs
to young victims. In the offence chart, the hover adds how many times more
common each offence is at spike hours. In the precinct chart, a click hides
an offence level, so the reader can keep only felonies. The density map
zooms into any neighbourhood or station (Fig.~\ref{fig:map}), and in the
dashboard these figures are linked by clicks (Section~\ref{sec:dashboard}).

% =============================================================================
\section{Dashboard}\label{sec:dashboard}
The Shiny dashboard gathers our figures in the order of the analysis
(Fig.~\ref{fig:dash}). Its menu is the layered (Sugiyama) diagram of the
analysis, from the three data sources through the four views by hour,
offence, borough and station to the plots and the app. A click on any box
opens its page, and the menu marks where the reader is. Each page asks one
question, and the arrows of the diagram become clicks between plots. An
hour opens its weekday view, an offence level opens its offences, and a
borough opens its precincts. Three controls set the victims shown (under
18, all ages or complaints without a person as victim), the kind of day in
the borough view, and victims or all complaints in the offence view.
Previous and Next buttons give a guided tour.

\begin{figure*}[t]
\centering
\figfile{figs/dashboard.png}{\textwidth}
\caption{The dashboard on the density map, featuring the interactive Sugiyama
diagram as its menu.}
\label{fig:dash}
\end{figure*}

% =============================================================================
\section{Discussion}\label{sec:discussion}
Our results give the Mayor and the NYPD three decisions.

\textit{When.} Reinforce the network on class days from 6h to 9h and from
13h to 17h, above all at 7h and 15h (Fig.~\ref{fig:p3}). The school
calendar is published in advance, so these hours can be planned by date.
About 40\% of the young victims at these hours were on a bus, at a bus stop
or at a bus terminal (Section~\ref{sec:map}), so this presence must reach
the buses and not only the subway.

\textit{What.} At spike hours, officers should expect fare evasion and
harassment (Fig.~\ref{fig:what}), with sexual abuse and assault~3 against
people. Fare evasion complaints partly measure police checks, so they alone
should not decide where patrols go.

\textit{Where.} Counts send patrols to Manhattan, where most riders and most
victims are. Young victims at spike hours lean towards Brooklyn and Queens
(Fig.~\ref{fig:where}), and per rider the rate peaks at Broadway Junction,
Franklin Street and 149 Street/Grand Concourse (Fig.~\ref{fig:stations}). Patrols
should follow transfer points in these boroughs (Section~\ref{sec:map}).

Our evidence has limits. Complaints count reported offences, not victims or
crimes, and some times are rounded (Section~\ref{sec:hours}). The MTA counts
only paid entries, so fare evaders and transfers are missing. We did not
test other values for the 300 m match or the minimum of 20 victims
(Section~\ref{sec:mta}), and on weekdays without classes the share of young
victims rests on 1 to 10 victims per school year.

% =============================================================================
\section{Conclusion}\label{sec:conclusion}
Risk on New York City public transport follows the school bell, and young
victims revealed it. Over the whole day, 8.1\% of victims are under 18, but
on class days they make up 25\% of all victims at 7h and 31\% at 15h,
against 3\% and 7\% on days without classes. The gap holds in all six school
years, and the spike hours run from 6h to 9h and from 13h to 17h.

From young victims we moved to all ages, kinds of day and the week. The
morning peak reaches every age, while the afternoon peak belongs to
students. Weekends, holidays, the summer break and the COVID closure show
neither peak, and across the week victims peak at 8h and 15h from Monday to
Friday, while weekend victims shift to the night.

At spike hours, fare evasion rises from 19\% to 27\% of complaints, and
harassment, sexual abuse and assault~3 gain share among offences against
people. Violations replace felonies, yet spike hours still hold 41.7\% of
felonies in 37.5\% of the day.

From boroughs to precincts and stations, counts and rates disagree.
Manhattan holds the most victims, 44\% at other hours, but only 28\% of
those under 18, and both shares fall at spike hours, as young victims move
to Brooklyn (32\%) and Queens (22\%). Precinct 14 in Midtown leads with 985
victims, and Grand Central and Times Square lead the station counts, because
millions of riders pass through them. Per rider, Broadway Junction in
Brooklyn leads with 22.1 victims per million riders, ahead of Franklin
Street and 149 Street/Grand Concourse, and young victims spread along lines
and transfer points, 40\% of them on buses.

The school calendar is published in advance, so the NYPD can plan patrols
by date and hour, on buses as well as the subway, in Brooklyn and Queens as
well as Manhattan, and against harassment and fare evasion. Future work
could add bus ridership, study weekend nights and compute rates per resident
for each borough.

% =============================================================================
\section*{Tools and Use of AI}
We used R~\cite{r} with dplyr~\cite{dplyr} and tidyr~\cite{tidyr} for the
data, ggplot2~\cite{ggplot2} and plotly~\cite{plotly} for the figures and
Shiny~\cite{shiny} for the dashboard, and reused no code from other groups
or external sources. As declared in the weekly progress checks, Claude
helped with the data code (such as the MTA download and the station match),
the figure code, the Shiny app and the writing of the text.

\bibliographystyle{IEEEtran}
\bibliography{references}

\end{document}
