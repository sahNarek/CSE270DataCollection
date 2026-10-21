-- Player-season building block for the CSE 270 GOAT lecture.
-- Source of truth for this query is GoatFootballScraper (R/GoatFootballScraper.R).
-- Season is Transfermarkt saison_id (2012 = 2012/13).
-- Competitions: top five leagues + Champions League + Europa League.

SELECT
  a.player_id,
  any_value(a.player_name) AS PlayerName,
  g.season AS Season,
  COUNT(*) AS Appearances,
  SUM(a.minutes_played) AS MinutesPlayed,
  SUM(a.goals) AS Goals,
  SUM(a.assists) AS Assists,
  SUM(CAST(cg.is_win AS INTEGER)) AS GamesWon,
  AVG(
    CASE
      WHEN cg.is_win THEN 3
      WHEN cg.own_goals = cg.opponent_goals THEN 1
      ELSE 0
    END
  ) AS PPG
FROM appearances a
JOIN games g USING (game_id)
INNER JOIN club_games cg
  ON a.game_id = cg.game_id
 AND a.player_club_id = cg.club_id
WHERE a.competition_id IN ('GB1', 'ES1', 'IT1', 'FR1', 'L1', 'CL', 'EL')
  AND a.minutes_played > 0
GROUP BY a.player_id, g.season;
