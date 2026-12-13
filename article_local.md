% =============================================================================
% Data Visualization 2026/27 - Project Development (PD) article - Group F
% IEEE conference format, max 6 pages (references included in the count unless
% the professor says otherwise).
%
% How this file works
%   - Figures are read from the figs/ folder next to this file (Overleaf). A
%     figure that does not exist yet is drawn as a grey placeholder with its
%     file name, so the file always compiles.
%   - Fig. 2 (the dashboard) is two columns wide (figure*). IEEEtran places it
%     at the top of the page after the one where it is defined, so it is
%     defined at the start of Section III, where it is first cited.
%   - \showtopicsfalse (line ~45) hides any "To write" box left in the text.
%   - [TODO: ...] in red marks a number or fact that still has to be checked.
%
% Compile: pdflatex -> bibtex -> pdflatex -> pdflatex (or latexmk -pdf).
% =============================================================================
\documentclass[conference]{IEEEtran}

\usepackage[utf8]{inputenc}
\usepackage[T1]{fontenc}
\usepackage{graphicx}
\usepackage{booktabs}
\usepackage{xcolor}
\usepackage{url}
\usepackage{cite}
\usepackage{subcaption}
\usepackage{comment}
\usepackage{siunitx}
\sisetup{group-separator={,}, group-minimum-digits=4}

% Figure that falls back to a placeholder box when the file does not exist yet.
% The width goes through a length, so fractions such as 0.9\linewidth also work
% in the placeholder.
\newlength{\figw}
\newcommand{\figfile}[2]{%
  \IfFileExists{#1}{\includegraphics[width=#2]{#1}}{%
    \setlength{\figw}{#2}%
    \fbox{\parbox[c][0.45\figw][c]{0.95\figw}{\centering\footnotesize\textcolor{gray}{Figure to do:\\\texttt{\detokenize{#1}}}}}}}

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
days and join it to every date. We call an hour a spike hour when the share of
victims under 18 on class days reaches 1.5 times its value on days without
classes, and we extend each window along the steep climb and fall around it.
We also match complaints to MTA subway stations to count victims per rider.
Spike hours run from 6h to 9h and from 13h to 17h. On class days, victims under
18 make up 25\% of all victims at 7h and 31\% at 15h, against 3\% and 7\% on
days without classes. In all six school years, the share on class days is
about three times the share on weekdays without classes, or more. At spike
hours, fare evasion accounts for 27\% of complaints, against 19\% at other
hours, and Manhattan holds 40\% of victims, against 44\% at other hours. Per
rider, Broadway Junction leads with 22.1 victims at spike hours per million
riders. We deliver the results in an interactive Shiny dashboard that uses the
diagram of the analysis as its menu.
\end{abstract}

\begin{IEEEkeywords}
data visualization, public transport safety, NYPD complaints, school calendar, interactive dashboard
\end{IEEEkeywords}

% =============================================================================
\section{Introduction}
We study the victims of crimes on New York City public transport: which age
groups are most affected, at which hours, and how school days differ from
days without classes. Our source is the NYPD Complaint Data, with 3,386,974
complaints reported from January 2020 to June 2026.

The Mayor and the NYPD can use our results to decide when to reinforce patrols
on the network, where to send them and which offences to target. The NYPD
already ties teenagers on the subway to the school day. Its Chief of Transit,
Joseph Gulotta, says teenagers ride on top of subway cars ``before school and
after school''~\cite{amny_surfing}. Our results show that, at these same
hours, teenagers also make up an unusually large share of the victims.

We reached this question step by step. We cleaned the data and repaired the
hour of occurrence. Counts by borough and by hour held no surprise, as places
and hours with more people also had more complaints. The share of victims
under 18 breaks this pattern. A share does not grow with the crowd, yet on
public transport it peaked at 7h and 15h, at the start and the end of the
school day. Of our four initial hypotheses, two, on school commutes and on
subway complaints, led us to public transport. We then built a NYC public
school calendar and joined it to every complaint, matched complaints to MTA
subway stations to count victims per rider, turned the key figures into
interactive plotly charts and gathered them in a Shiny dashboard.

We make five contributions:
\begin{itemize}
  \item We decode the undocumented victim code L as police officers
        (Section~\ref{sec:lcode}), which started our second hypothesis, H2.
  \item We set the hour to unknown for complaints recorded at 00h00, 00h01
        and 12h00, times that appear 24 to 100 times more often than the
        minutes around them (Section~\ref{sec:hours}).
  \item We compile a NYC public school calendar from the 2019/20 to the
        2025/26 school year, with a source for every date, and join it to
        each complaint (Section~\ref{sec:calendar}).
  \item We match complaints to MTA station complexes by their coordinates
        and count victims per million riders (Section~\ref{sec:mta}).
  \item We build a dashboard whose menu is a layered (Sugiyama) diagram of
        the analysis (Section~\ref{sec:dashboard}).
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
(Section~\ref{sec:support}). Without it, an analysis would either mix these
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
added 00h01 after a first test, in which subway felonies showed a false peak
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

\subsection{Public transport and the school calendar}\label{sec:calendar}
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

We joined the calendar to every date and gave each date one label. Class days
are the regular weekdays of the school year. Holiday or recess covers the
weekdays without classes inside the school year, including two remote days.
Summer break covers the weekdays between the last and the first day of
school. COVID covers the weekdays from 16 March 2020, when school buildings
closed, to 12 September 2021, the day before the full return to classrooms.
Saturdays and Sundays outside that period are weekends. We left out the
weekends of the COVID period and nine partial days, when only some grades
stayed home.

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
in precincts 25 and 26. We link each subway complaint to the nearest MTA
station complex by straight-line distance (haversine formula), when that
complex lies within 300 m. Large stations have entrances several blocks
apart, so a shorter limit would lose complaints, while 300 m rarely reaches
the next station. With this limit we linked 95.1\% of the complaint
locations. We leave out stations with fewer than 20 victims at spike hours,
because with few victims one complaint moves the rate a lot. With 2 victims,
one more raises the rate by 50\%, and with 20 victims by 5\%.

% =============================================================================
\section{From Exploration to the Question}\label{sec:eda}

\begin{figure}[t]
\centering
\begin{subfigure}[b]{0.49\columnwidth}
  \centering
  \figfile{figs/boro_crime_frequency.png}{\linewidth}
  \caption{Complaints per borough, 2020 to 2026.}
  \label{fig:boro}
\end{subfigure}\hfill
\begin{subfigure}[b]{0.49\columnwidth}
  \centering
  \figfile{figs/complaints_by_hour.png}{\linewidth}
  \caption{Share of complaints at each hour, 2020 to 2025 (P11).}
  \label{fig:hour}
\end{subfigure}
\caption{The first counts, by borough and by hour. Counts alone mostly show
where and when people are.}
\label{fig:explore}
\end{figure}

% Two columns wide: IEEEtran puts it at the top of the next page.
\begin{figure*}[t]
\centering
\figfile{figs/dashboard.png}{\textwidth}
\caption{The dashboard on P1, the share of victims under 18 on public
transport at each hour, 2020 to 2025, with the hover at 15h. Grey bands mark
the spike hours and dashed lines their peak hours. The menu on the left is
the layered (Sugiyama) diagram of the analysis, and each box opens a page
with one question.}
\label{fig:dash}
\end{figure*}

Our first plots were simple complaint counts. Brooklyn and Manhattan lead the
boroughs (Fig.~\ref{fig:boro}), and across the day complaints climb from a
low at 5h to a plateau between 15h and 18h (Fig.~\ref{fig:hour}). Both
patterns follow the crowd. A borough or an hour with more people also has
more complaints, so these counts mostly measure where and when people are.

On public transport, however, 8.1\% of victims are under 18 over the whole
day (\num{3745} of \num{46025}), but the share jumps to about 15\% at 7h and
to 20.4\% at 15h (Fig.~\ref{fig:dash}). A share does not grow with the number
of riders, since more riders also bring more adult victims. On subway
weekdays, the share of the day's victims under 18 that falls at 15h is far
above the share of the day's riders at that hour (dashboard, P12), so more
riders alone do not explain the peak. The two peaks sit at the start and the
end of the school day, and this pattern gave us our question.

To test it, we compare class days with days without classes, which join
weekends, holidays and recesses, and the summer break. We call an hour a
spike hour when the share of victims under 18 on class days reaches at least
1.5 times the share on days without classes at the same hour. On class days
this share reaches 25.3\% at 7h and 31.1\% at 15h, against thresholds of
4.6\% and 10.2\%. The hours from 6h to 9h and from 14h to 17h pass the rule.
We also look at the slope of the curve, so each window runs from the hour
where the climb starts to the hour where the fall ends, with a change of at
least 2 points per hour. For this reason we include 13h, which stays below
the rule (8.0\% against 10.4\%) but starts the afternoon climb, from 6.0\% at
12h to 27.8\% at 14h. Our spike hours run from 6h to 9h and from 13h to 17h.

We reached this question through four initial hypotheses, on night crime, on
assaults on officers, on young victims travelling to and from school, and on
subway complaints. The hypothesis on young victims became the thread of this
paper, because it explains the anomaly above. The others failed or became
supporting results (Table~\ref{tab:hyp}).

% =============================================================================
\section{Hypotheses and Results}\label{sec:hyp}
Each hypothesis has a criterion fixed before we ran the code, so the data can
confirm or refute it, a figure that tests it and a verdict
(Table~\ref{tab:hyp}). The one exception is the 50\% threshold of H4a, which
we set after the first results. We present the results in the order of our
question, when, what and where, then the supporting hypotheses and the
discarded ones.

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

\subsection{When: class days (main hypothesis)}
Fig.~\ref{fig:p3} tests H3 in each school year. On weekdays with classes,
victims under 18 make up between 22\% and 34\% of all victims at 7h and 15h,
against 5\% to 8\% on weekdays without classes. Every school year passes the
criterion of 1.5 times, and the lowest ratio, about 3 times, comes in
2024/25 and 2025/26. Without classes, however, only 1 to 10 victims under 18
appear at these hours in each school year, and the partial years 2019/20 and
2025/26 rest on 1 and 2. The peaks also hold in counts, not only in shares.
Per 100 class days, 32 victims under 18 appear at 7h and 71 at 15h, against
3 and 8 per 100 weekdays without classes (dashboard, P3, under 18 per day).

For all ages, with the five age groups averaged, class days pass the 1.5
rule only at 7h, 8h and 15h. When each group counts by its share of victims,
only 7h and 8h pass (dashboard, P3, all ages). The morning peak reaches
victims of every age, while the afternoon peak belongs mostly to victims
under 18. With the slope rule of Section~\ref{sec:eda}, all these peaks hold.

\begin{figure}[t]
\centering
\figfile{figs/victims.png}{\columnwidth}
\caption{Share of victims under 18 at 7h and 15h per school year, on weekdays
with and without classes. Dashed: 1.5 times the share without classes. The
labels give the victims under 18 behind each bar.}
\label{fig:p3}
\end{figure}

\subsection{What: the offences behind the spikes}
Each level of offence spreads over the day in its own way (dashboard, P6,
across the day). Felonies keep a larger share at night, about 4\% per hour
between 1h and 3h. Violations peak in the morning, at 7h and 8h, and all
three levels peak in the afternoon spike hours.

Compared with other hours, spike hours bring more misdemeanors (from 42.0\%
to 44.2\% of complaints) and more violations (from 18.0\% to 23.1\%), and
fewer felonies (from 40.0\% to 32.7\%) (dashboard, P6). Felonies still
matter at these hours. The spike hours cover 9 of the 24 hours of the day,
or 37.5\%, and hold \num{7013} of the \num{16833} felonies, or 41.7\%,
slightly more than their share of the day.

Among the most common offences with a person as victim, sexual abuse, both
kinds of harassment and assault~3 take a larger share at spike hours
(dashboard, P7). Complaints whose victim is a business or the State carry no
age, so this view leaves them out. With them included, fare evasion stands
out the most, with 27.2\% of complaints at spike hours against 19.3\% at
other hours (dashboard, P7, all complaints). These complaints also reflect
police checks, and not only evasion. Police tickets on the subway and buses,
mostly for fare evasion, rose 80\% in the first three months of 2023 during a
crackdown~\cite{amny_fare}.

The offences that weigh most at spike hours are assault~3, sexual abuse and
harassment, together with violations and misdemeanors. Fare evasion joins
them when we count complaints without a person as victim.

\subsection{Where: boroughs, precincts and stations}
Manhattan holds the largest share of victims on public transport, but less
so at spike hours. On class days it holds 39.5\% of the victims at spike
hours, against 44.2\% at other hours, and the Bronx, Brooklyn, Queens and
Staten Island all gain share (Fig.~\ref{fig:boroughs}). Victims under 18 lean
further away. At spike hours Manhattan holds 22.1\% of them, against 28.2\%
at other hours, while Brooklyn rises to 31.8\% and Queens to 22.0\%
(dashboard, P5).

Counts of victims by station repeat the pattern of Section~\ref{sec:eda}.
Grand Central (171 victims at spike hours) and Times Square (149) lead, and
Precinct 14 in Midtown, which covers both, leads the precincts with 985
victims, more than twice the next one (dashboard, P8 and P10). These stations
lead because millions of riders pass through them.

Per rider, the ranking changes (Fig.~\ref{fig:rider}). Broadway Junction in
Brooklyn leads with 22.1 victims at spike hours per million riders, followed
by Franklin Street in Lower Manhattan (12.5) and 149 Street/Grand Concourse
in the Bronx (11.2). Grand Central and Times Square drop out of the top ten.
A patrol plan based on counts would send officers to the busiest hubs, while
among stations with at least 20 victims, the rate per rider is highest at
Broadway Junction.

\begin{figure}[t]
\centering
\begin{subfigure}[b]{\columnwidth}
  \centering
  \figfile{figs/1_boroughs.png}{0.9\linewidth}
  \caption{Share of the victims in each borough, at spike hours and at other
  hours (P4).}
  \label{fig:boroughs}
\end{subfigure}\\[4pt]
\begin{subfigure}[b]{\columnwidth}
  \centering
  \figfile{figs/4_stations_per_rider.png}{\linewidth}
  \caption{Subway stations with the most spike-hour victims per million
  riders, among stations with at least 20 victims (P9).}
  \label{fig:rider}
\end{subfigure}
\caption{Where the victims on public transport are, on class days, 2020 to
2025.}
\label{fig:where}
\end{figure}

\subsection{Supporting hypotheses}\label{sec:support}
H2 grew out of the L code (Section~\ref{sec:lcode}). For each precinct and
year, under NYPD jurisdiction, its ratio divides the precinct's share of the
city's assaults on officers by its share of all complaints. Of the 67
precincts with at least 50 assaults, three meet the criterion, precincts 6
and 84 in all six years and precinct 5 in five. Together they hold 8.1\% of
the assaults on officers but only 3.1\% of all complaints, about 2.6 times
what their volume would suggest. H4a holds. Fare evasion and transit-rule
offences went from 17 subway complaints in 2020 to \num{16934} in 2025 and
make up 63\% of the rise, while felonies grew 1.7 times. H4b holds in part.
In 2024--2025, 5 of the 15 stations with the most felonies are missing from
the top 15 by total complaints, and year by year the missed stations are
never the same (project folder, \texttt{fig/02\_exploration}).

\subsection{What we discarded, and why}
Our first H1, ``reported crime does not distribute randomly'', set no
threshold the data could contradict, so we reformulated it. H1.1, that most
felony assaults and grand larcenies in the Bronx occur at night (21h00 to
4h59), was refuted, since the night share reached at most 38.5\% and 25.8\%.
H1.2, that over a third of petit larcenies in Manhattan and the Bronx occur
from 15h00 to 18h59, was also refuted, since the share never exceeded 29.0\%
(project folder, \texttt{fig/02\_exploration}).

The first H2 asked whether adults use children in drug crimes, which the data
never record, and only 481 of \num{73125} drug suspects of known age were
under 18. Its second version compared the share of suspects under 18 across
boroughs, but it led to the same decisions as for adults. The first H3 relied
on commutes and time after school, which the data never record either, so we
kept class days.

% =============================================================================
\section{On the Map}\label{sec:map}
Fig.~\ref{fig:map} places the \num{2114} victims under 18 at the spike hours
of class days on a street map of the city, without the complaints that lack
coordinates and the default point of precinct 115 (Section~\ref{sec:data}).
The map shows a network and not a single hotspot. Young victims follow the
subway lines and the bus routes through every borough, and about 40\% of
them were on a bus, at a bus stop or at a bus terminal.

The darker spots sit at transfer points. The busiest single point, the 125
Street station in East Harlem, holds 13 victims in six years. Downtown
Brooklyn around Jay Street/Borough Hall and Atlantic Avenue, the stations
along Eastern Parkway and at Broadway Junction, and the St.~George terminal
on Staten Island, where buses meet the ferry, follow with 9 or 10 victims
each. No single place concentrates the problem, so a patrol plan for these
hours has to cover lines and transfer points, beyond a few stations.

\begin{figure}[t]
\centering
\figfile{figs/5_density_map.png}{\columnwidth}
\caption{Density of victims under 18 on public transport at the spike hours
of class days, 2020 to 2025. Darker means more victims. Map tiles: Esri,
HERE, Garmin, OpenStreetMap contributors.}
\label{fig:map}
\end{figure}

\section{Interactive Figures}\label{sec:interactive}
Each interactive figure adds something that a static plot cannot show. In the
hourly share of victims under 18 by kind of day (P3), only class days and
weekends show at first, and one click on the legend adds holidays, summer or
COVID, so the reader compares two kinds of day at a time. The hover gives the
number of victims behind each share, as at 15h in Fig.~\ref{fig:dash}, which
shows where a high share rests on few victims. The same figure for all ages
lets the reader check that the afternoon peak belongs mostly to young
victims. In P11 and P12, the hover gives the complaints, riders or victims
behind each hourly share. In the most common offences (P7), the hover adds
how many times more common each offence is at spike hours. In the precincts
(P10), a click on a level hides it, so the reader can keep only the felonies
and see the ranking that matters for violent crime. The density map can be
zoomed into any neighbourhood or station (Fig.~\ref{fig:map}).

Outside the dashboard, the hover on the H2 heatmap gives the assaults and
complaints behind each ratio, which tells a ratio built on many cases from
one built on a few. For H4, the hover on the station ranking gives each
station's rank in both lists, and a range slider on the monthly chart zooms
into October 2023, when fare evasion and transit-rule complaints jumped from
111 to 521 while felonies stayed flat (project folder,
\texttt{fig/03\_interactive}).

% =============================================================================
\section{Dashboard}\label{sec:dashboard}
The Shiny dashboard gathers our figures in the order of the analysis
(Fig.~\ref{fig:dash}). Its menu is the layered (Sugiyama) diagram of the
analysis, from the three data sources through the four views by hour,
offence, borough and station to the plots and the app. A click on any box
opens its page, and the menu marks where the reader is. Each page asks one
question, and the arrows of the diagram become clicks between plots. A click
on an hour in the hourly share (P1) opens the weekday view of that hour (P2),
a click on a level of offence (P6) opens its offences (P7), and a click on a
borough (P4) opens its precincts (P10). Four controls change what a plot
shows: in P3, victims under 18 as a share or per day, all ages averaged or
weighted, or all ages with the complaints without a person as victim; in P5,
the kind of day; in P6, spike against other hours or each level across the
day; and in P7, victims or all complaints. Previous and Next buttons follow
the story for a guided tour. It opens with the crowd, the complaints by hour
(P11) and the subway riders against the victims (P12), before the shares of
P1 break that pattern.

% =============================================================================
\section{Discussion}\label{sec:discussion}
Our results support three decisions for the Mayor and the NYPD.

\textit{When.} On class days, the network needs more presence at the start
and the end of the school day, from 6h to 9h and from 13h to 17h, with the
peaks at 7h and 15h (Figs.~\ref{fig:dash} and~\ref{fig:p3}). About 40\% of
the young victims at these hours were on a bus, at a bus stop or at a bus
terminal (Section~\ref{sec:map}), so this presence has to reach the bus
network and not only the subway.

\textit{Where.} Patrols placed by counts go to the Midtown hubs, where most
riders pass. Per rider, the rate is highest at stations such as Broadway
Junction, Franklin Street and 149 Street/Grand Concourse
(Fig.~\ref{fig:rider}), and young victims lean towards Brooklyn and Queens
(dashboard, P5). Transfer points across the boroughs deserve the extra
presence, beyond a few central stations (Fig.~\ref{fig:map}).

\textit{What.} At spike hours, harassment, assault~3 and sexual abuse take a
larger share of the offences against people (dashboard, P7). Fare evasion
complaints follow police checks, so they should not decide where patrols go.
Stations for violent crime should be ranked by felonies, and the ranking
redone every year, since the stations it misses change from one year to the
next (Section~\ref{sec:support}).

Our evidence has limits. Complaints count reported offences, not victims or
crimes, and some hours carry rounded times (Section~\ref{sec:hours}). The
MTA counts only paid entries, so fare evaders and transfers are missing, and
it has no school calendar. We also did not test other values for the 300 m
match or the minimum of 20 victims (Section~\ref{sec:mta}). On weekdays
without classes, the share of young victims rests on 1 to 10 victims per
school year.

% =============================================================================
\section{Conclusion}\label{sec:conclusion}
The risk for young victims on New York City public transport concentrates
around 7h and 15h, at the start and the end of the school day. It follows the
school calendar, which is published in advance. On class days, victims under
18 make up 25\% of all victims at 7h and 31\% at 15h, against 3\% and 7\% on
days without classes, and the gap holds in all six school years. The NYPD can
therefore plan for these hours by date and hour, before they happen, instead
of reacting to complaints.

The second lesson concerns how to measure. Counts point to Midtown, where
most riders are. Shares and rates per rider point elsewhere, to Brooklyn and
Queens, to transfer points and to stations such as Broadway Junction. Clean
hours, a school calendar and ridership changed where patrols should go.

Future work could add bus ridership, since about 40\% of the young victims
were on a bus or at a bus stop or terminal, study the night hours of
weekends, and compute rates per resident for each borough.

% =============================================================================
\section*{Tools and Use of AI}
We used R~\cite{r} with dplyr~\cite{dplyr} and tidyr~\cite{tidyr} for the
data, ggplot2~\cite{ggplot2} and plotly~\cite{plotly} for the figures and
Shiny~\cite{shiny} for the dashboard, and reused no code from other groups
or external sources. The street map of Fig.~\ref{fig:map} uses Esri's light
grey basemap tiles. As declared in the weekly progress checks, Claude helped
with the data code (such as the MTA download and the station match), the
figure code, the Shiny app and the writing of the text.

\bibliographystyle{IEEEtran}
\bibliography{references}

\end{document}
