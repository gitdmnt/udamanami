//! `/cclemon <opponent>`: CC Lemon, a two-player duel by buttons. Each turn both players pick a move in secret (the
//! press is answered to the presser alone); the moves are revealed when both are in, and either someone wins or the
//! next turn starts. A turn that is not settled in 15 seconds ends the game: the one who picked wins, nobody if
//! neither did.
//!
//! The rules and the words are the old `app/src/cclemon.rs`'s, except that the old embeds are plain text (a host
//! cannot send embeds) and a turn's button message is not deleted (a host cannot) but loses its buttons.
//! A game lives in memory, one entry per turn, found by the id in the buttons' `custom_id`
//! (`cclemon:<turn id>:<move>`); a press after a restart finds nothing and is told so.

use std::collections::HashMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use ioti_core::Core;
use ioti_discord::{Button, ButtonPress, ButtonReply, HostCall, HostCommand, HostOption, OptionKind};

use super::chat::Chat;
use super::slash::opt;

const PREFIX: &str = "cclemon";
const TIMEOUT: Duration = Duration::from_secs(15);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Action {
    Charge,
    Barrier,
    Bomber,
    Sword,
    Meteor,
}

const ACTIONS: [Action; 5] = [Action::Charge, Action::Barrier, Action::Bomber, Action::Sword, Action::Meteor];

impl Action {
    fn key(self) -> &'static str {
        match self {
            Self::Charge => "charge",
            Self::Barrier => "barrier",
            Self::Bomber => "bomber",
            Self::Sword => "sword",
            Self::Meteor => "meteor",
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::Charge => "チャージ",
            Self::Barrier => "バリア",
            Self::Bomber => "ボンバー",
            Self::Sword => "ソード",
            Self::Meteor => "メテオ",
        }
    }

    const fn cost(self) -> u8 {
        match self {
            Self::Charge | Self::Barrier => 0,
            Self::Bomber => 1,
            Self::Sword => 2,
            Self::Meteor => 5,
        }
    }

    fn of_key(key: &str) -> Option<Self> {
        ACTIONS.into_iter().find(|a| a.key() == key)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct Player {
    id: String,
    mana: u8,
    action: Option<Action>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Side {
    First,
    Second,
}

#[derive(Debug, PartialEq, Eq)]
enum ActionError {
    UnknownUser,
    NotEnoughCost,
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct Game {
    players: [Player; 2],
    turn: u8,
}

impl Game {
    fn new(first: &str, second: &str) -> Self {
        let player = |id: &str| Player { id: id.into(), mana: 0, action: None };
        Self { players: [player(first), player(second)], turn: 1 }
    }

    /// As before, a second pick in a turn replaces the first and keeps what the first did to the mana.
    fn action(&mut self, user: &str, action: Action) -> Result<(), ActionError> {
        let player = (self.players.iter_mut())
            .find(|p| p.id == user)
            .ok_or(ActionError::UnknownUser)?;
        if action == Action::Charge {
            player.mana = player.mana.saturating_add(1);
        } else if player.mana >= action.cost() {
            player.mana -= action.cost();
        } else {
            return Err(ActionError::NotEnoughCost);
        }
        player.action = Some(action);
        Ok(())
    }

    fn selected(&self) -> Option<(Action, Action)> {
        Some((self.players[0].action?, self.players[1].action?))
    }

    fn next_turn(&mut self) {
        self.turn += 1;
        for p in &mut self.players {
            p.action = None;
        }
    }

    /// The status of the turn, the moves shown once both are in.
    fn board(&self) -> String {
        let shown = self.selected();
        let mut out = format!("**ターン{}**", self.turn);
        for (i, p) in self.players.iter().enumerate() {
            out.push_str(&format!("\nplayer {}　<@{}>　マナ `{}`", i + 1, p.id, p.mana));
            if let Some((a, b)) = shown {
                out.push_str(&format!("　技 {}", [a, b][i].name()));
            }
        }
        out
    }
}

/// Who wins when `a` meets `b`; None when the turn goes on.
fn fight(a: Action, b: Action) -> Option<Side> {
    use Action::*;
    match (a, b) {
        (Charge | Barrier, Charge | Barrier) => None,
        // An attack beats charging.
        (Bomber | Sword, Charge) => Some(Side::First),
        (Charge, Bomber | Sword) => Some(Side::Second),
        // The same kind of attack cancels out.
        (Bomber, Bomber) | (Sword, Sword) | (Meteor, Meteor) => None,
        // The barrier stops the bomber.
        (Bomber, Barrier) | (Barrier, Bomber) => None,
        // The sword breaks the barrier.
        (Sword, Barrier) => Some(Side::First),
        (Barrier, Sword) => Some(Side::Second),
        // The bomber beats the sword.
        (Bomber, Sword) => Some(Side::First),
        (Sword, Bomber) => Some(Side::Second),
        // The meteor beats the rest.
        (Meteor, _) => Some(Side::First),
        (_, Meteor) => Some(Side::Second),
    }
}

/// A turn waiting for its moves.
struct Turn {
    game: Game,
    channel: String,
    /// The messages of the turn: its status, and the one with the buttons.
    status: String,
    buttons: String,
}

pub(super) struct Games {
    turns: Mutex<HashMap<u64, Turn>>,
    next: AtomicU64,
    timeout: Duration,
}

impl Games {
    fn new(timeout: Duration) -> Arc<Self> {
        Arc::new(Self { turns: Mutex::default(), next: AtomicU64::new(1), timeout })
    }

    /// Takes the turn out: whoever does settles it, once.
    fn take(&self, id: u64) -> Option<Turn> {
        self.turns.lock().unwrap().remove(&id)
    }
}

fn buttons(id: u64) -> Vec<Button> {
    (ACTIONS.into_iter())
        .map(|a| Button {
            custom_id: format!("{PREFIX}:{id}:{}", a.key()),
            label: format!("{} ({})", a.name(), a.cost()),
            ..Button::default()
        })
        .collect()
}

/// Posts the turn's status and buttons, and gives the turn its time.
async fn start_turn(games: &Arc<Games>, chat: Arc<dyn Chat>, channel: &str, game: Game) -> anyhow::Result<()> {
    let status = chat.send(channel, &game.board()).await?;
    let id = games.next.fetch_add(1, Ordering::SeqCst);
    let message = chat.send_buttons(channel, "技を選んでね", &buttons(id)).await?;
    let turn = Turn { game, channel: channel.into(), status, buttons: message };
    games.turns.lock().unwrap().insert(id, turn);
    let games = games.clone();
    tokio::spawn(async move {
        tokio::time::sleep(games.timeout).await;
        if let Some(turn) = games.take(id)
            && let Err(e) = expire(chat, turn).await
        {
            tracing::warn!("cclemon: {e:#}");
        }
    });
    Ok(())
}

/// The turn ran out: the buttons go, and the one who picked wins.
async fn expire(chat: Arc<dyn Chat>, turn: Turn) -> anyhow::Result<()> {
    let result = match (turn.game.players[0].action, turn.game.players[1].action) {
        (Some(_), None) => format!("時間切れで<@{}>の勝ち", turn.game.players[0].id),
        (None, Some(_)) => format!("時間切れで<@{}>の勝ち", turn.game.players[1].id),
        _ => "時間切れで引き分け".to_string(),
    };
    chat.edit(&turn.channel, &turn.buttons, None, Some(&[])).await?;
    chat.send(&turn.channel, &result).await?;
    Ok(())
}

/// Both moves are in: shows them, then ends the game or starts the next turn.
async fn finish(games: &Arc<Games>, chat: Arc<dyn Chat>, turn: Turn) -> anyhow::Result<()> {
    let Turn { mut game, channel, status, buttons: message } = turn;
    chat.edit(&channel, &message, None, Some(&[])).await?;
    chat.edit(&channel, &status, Some(&game.board()), None).await?;
    let (a, b) = game.selected().expect("both moves are in");
    match fight(a, b) {
        Some(side) => {
            let winner = &game.players[side as usize].id;
            chat.send(&channel, &format!("<@{winner}>の勝ち")).await?;
        }
        None => {
            game.next_turn();
            start_turn(games, chat, &channel, game).await?;
        }
    }
    Ok(())
}

/// A press: answered to the presser alone at once; the rest goes on in the background.
async fn press(games: &Arc<Games>, chat: Arc<dyn Chat>, user: &str, custom_id: &str) -> ButtonReply {
    let mut parts = custom_id.split(':').skip(1);
    let (Some(id), Some(action)) = (
        parts.next().and_then(|s| s.parse::<u64>().ok()),
        parts.next().and_then(Action::of_key),
    ) else {
        return ButtonReply::Ignore;
    };
    let mut turns = games.turns.lock().unwrap();
    let Some(turn) = turns.get_mut(&id) else {
        return ButtonReply::Private("この対戦はもう終わってるよ".into());
    };
    let content = match turn.game.action(user, action) {
        Ok(()) => format!("{}を選択したよ", action.name()),
        Err(ActionError::UnknownUser) => "参加してないでしょ".to_string(),
        Err(ActionError::NotEnoughCost) => "コストが足りないよ".to_string(),
    };
    if turn.game.selected().is_some() {
        let turn = turns.remove(&id).expect("it was just found");
        drop(turns);
        let games = games.clone();
        tokio::spawn(async move {
            if let Err(e) = finish(&games, chat, turn).await {
                tracing::warn!("cclemon: {e:#}");
            }
        });
    }
    ButtonReply::Private(content)
}

pub(super) fn register(core: &Core) -> anyhow::Result<()> {
    let games = Games::new(TIMEOUT);
    let g = games.clone();
    ioti_discord::add_button_handler(
        core,
        PREFIX,
        Arc::new(move |p: ButtonPress| {
            let g = g.clone();
            Box::pin(async move { Ok(press(&g, Arc::new(p.rest), &p.user_id, &p.custom_id).await) })
        }),
    );
    ioti_discord::add_command(
        core,
        HostCommand {
            name: "cclemon".into(),
            description: "CCレモンをするよ！".into(),
            options: vec![HostOption {
                kind: OptionKind::User,
                ..opt("opponent", "対戦相手", true)
            }],
            run: Arc::new(move |call: HostCall| {
                let games = games.clone();
                Box::pin(async move {
                    let chat = Arc::new(call.rest);
                    let in_server = call.guild_id.is_some();
                    start(&games, chat, &call.channel_id, &call.user_id, in_server, call.options.get("opponent")).await
                })
            }),
        },
    )
}

/// The command: the asker is player 1. Like the old `!cclemon`, only in a server.
async fn start(
    games: &Arc<Games>,
    chat: Arc<dyn Chat>,
    channel: &str,
    asker: &str,
    in_server: bool,
    opponent: Option<&String>,
) -> anyhow::Result<String> {
    let Some(opponent) = opponent.filter(|_| in_server) else {
        return Ok("サーバーのチャンネルで、相手を指定して使ってね".into());
    };
    start_turn(games, chat, channel, Game::new(asker, opponent)).await?;
    Ok("CCレモンを始めるよ".into())
}

#[cfg(test)]
mod tests {
    use super::super::chat::tests::{Event, Fake};
    use super::*;

    fn private(text: &str) -> ButtonReply {
        ButtonReply::Private(text.into())
    }

    fn id(turn: u64, a: Action) -> String {
        format!("cclemon:{turn}:{}", a.key())
    }

    /// Lets the spawned work run (the fake answers at once).
    async fn settle() {
        tokio::time::sleep(Duration::from_millis(60)).await;
    }

    async fn begin(timeout: Duration) -> (Arc<Games>, Arc<Fake>) {
        let (games, fake) = (Games::new(timeout), Arc::new(Fake::default()));
        let out = start(&games, fake.clone(), "9", "1", true, Some(&"2".to_string())).await.unwrap();
        assert_eq!(out, "CCレモンを始めるよ");
        (games, fake)
    }

    #[test]
    fn the_moves_meet_as_before() {
        use Action::*;
        let wins = |a, b| fight(a, b);
        assert_eq!(wins(Charge, Barrier), None);
        assert_eq!(wins(Bomber, Charge), Some(Side::First));
        assert_eq!(wins(Charge, Sword), Some(Side::Second));
        assert_eq!(wins(Sword, Sword), None);
        assert_eq!(wins(Bomber, Barrier), None);
        assert_eq!(wins(Sword, Barrier), Some(Side::First));
        assert_eq!(wins(Barrier, Sword), Some(Side::Second));
        assert_eq!(wins(Bomber, Sword), Some(Side::First));
        assert_eq!(wins(Sword, Bomber), Some(Side::Second));
        assert_eq!(wins(Meteor, Meteor), None);
        assert_eq!(wins(Barrier, Meteor), Some(Side::Second));
        assert_eq!(wins(Meteor, Bomber), Some(Side::First));
    }

    #[test]
    fn mana_pays_for_moves() {
        let mut g = Game::new("1", "2");
        assert_eq!(g.action("3", Action::Charge), Err(ActionError::UnknownUser));
        assert_eq!(g.action("1", Action::Bomber), Err(ActionError::NotEnoughCost));
        g.action("1", Action::Charge).unwrap();
        g.action("1", Action::Charge).unwrap(); // a second pick adds to the mana again, as before
        assert_eq!(g.players[0].mana, 2);
        g.action("1", Action::Sword).unwrap();
        assert_eq!((g.players[0].mana, g.players[0].action), (0, Some(Action::Sword)));
        assert_eq!(g.selected(), None);
        g.action("2", Action::Barrier).unwrap();
        assert_eq!(g.selected(), Some((Action::Sword, Action::Barrier)));
        g.next_turn();
        assert_eq!((g.turn, g.selected()), (2, None));
    }

    #[test]
    fn the_board_hides_the_moves_until_both_are_in() {
        let mut g = Game::new("1", "2");
        assert_eq!(g.board(), "**ターン1**\nplayer 1　<@1>　マナ `0`\nplayer 2　<@2>　マナ `0`");
        g.action("1", Action::Charge).unwrap();
        g.action("2", Action::Barrier).unwrap();
        assert_eq!(
            g.board(),
            "**ターン1**\nplayer 1　<@1>　マナ `1`　技 チャージ\nplayer 2　<@2>　マナ `0`　技 バリア"
        );
    }

    #[tokio::test]
    async fn only_a_server_with_an_opponent() {
        let (games, fake) = (Games::new(TIMEOUT), Arc::new(Fake::default()));
        let said = "サーバーのチャンネルで、相手を指定して使ってね";
        assert_eq!(start(&games, fake.clone(), "9", "1", false, Some(&"2".into())).await.unwrap(), said);
        assert_eq!(start(&games, fake.clone(), "9", "1", true, None).await.unwrap(), said);
        assert!(fake.events().is_empty());
    }

    #[tokio::test]
    async fn the_buttons_make_a_round_trip() {
        let (games, fake) = begin(Duration::from_secs(60)).await;
        let status = |n: u8, a: u8, b: u8| format!("**ターン{n}**\nplayer 1　<@1>　マナ `{a}`\nplayer 2　<@2>　マナ `{b}`");
        let events = fake.events();
        assert_eq!(events[0], Event::Send("9".into(), status(1, 0, 0)));
        let Event::Buttons(ch, text, buttons) = &events[1] else { panic!("{events:?}") };
        assert_eq!((ch.as_str(), text.as_str()), ("9", "技を選んでね"));
        let shown: Vec<_> = buttons.iter().map(|b| (b.custom_id.as_str(), b.label.as_str())).collect();
        assert_eq!(
            shown,
            [
                ("cclemon:1:charge", "チャージ (0)"),
                ("cclemon:1:barrier", "バリア (0)"),
                ("cclemon:1:bomber", "ボンバー (1)"),
                ("cclemon:1:sword", "ソード (2)"),
                ("cclemon:1:meteor", "メテオ (5)"),
            ]
        );

        // Told to the presser alone: refusals and picks.
        let p = |u: &'static str, t: u64, a| {
            let (games, fake) = (games.clone(), fake.clone());
            async move { press(&games, fake, u, &id(t, a)).await }
        };
        assert_eq!(p("3", 1, Action::Charge).await, private("参加してないでしょ"));
        assert_eq!(p("2", 1, Action::Meteor).await, private("コストが足りないよ"));
        assert_eq!(p("1", 1, Action::Charge).await, private("チャージを選択したよ"));
        settle().await;
        assert_eq!(fake.events().len(), 2); // nothing yet: player 2 has not picked
        assert_eq!(p("2", 1, Action::Barrier).await, private("バリアを選択したよ"));
        settle().await;

        // Revealed, the buttons gone, and the next turn posted (1: status, 2: buttons).
        let events = fake.events();
        assert_eq!(events[2], Event::Edit("9".into(), "2".into(), None, Some(vec![])));
        assert_eq!(
            events[3],
            Event::Edit(
                "9".into(),
                "1".into(),
                Some("**ターン1**\nplayer 1　<@1>　マナ `1`　技 チャージ\nplayer 2　<@2>　マナ `0`　技 バリア".into()),
                None
            )
        );
        assert_eq!(events[4], Event::Send("9".into(), status(2, 1, 0)));
        assert!(matches!(&events[5], Event::Buttons(_, _, b) if b[0].custom_id == "cclemon:2:charge"));
        // The old turn's buttons are dead.
        assert_eq!(p("1", 1, Action::Charge).await, private("この対戦はもう終わってるよ"));

        // Turn 2: the bomber beats charging.
        p("1", 2, Action::Bomber).await;
        p("2", 2, Action::Charge).await;
        settle().await;
        assert_eq!(fake.events().last().unwrap(), &Event::Send("9".into(), "<@1>の勝ち".into()));
        assert_eq!(games.turns.lock().unwrap().len(), 0);
    }

    #[tokio::test]
    async fn a_garbled_press_is_ignored() {
        let (games, fake) = begin(Duration::from_secs(60)).await;
        assert_eq!(press(&games, fake.clone(), "1", "cclemon:x:charge").await, ButtonReply::Ignore);
        assert_eq!(press(&games, fake.clone(), "1", "cclemon:1:nope").await, ButtonReply::Ignore);
        assert_eq!(press(&games, fake.clone(), "1", "cclemon").await, ButtonReply::Ignore);
    }

    #[tokio::test]
    async fn timing_out_takes_the_buttons_away_and_the_one_who_picked_wins() {
        let (games, fake) = begin(Duration::from_millis(150)).await;
        press(&games, fake.clone(), "2", &id(1, Action::Charge)).await;
        tokio::time::sleep(Duration::from_millis(400)).await;
        let events = fake.events();
        assert_eq!(events[2], Event::Edit("9".into(), "2".into(), None, Some(vec![])));
        assert_eq!(events[3], Event::Send("9".into(), "時間切れで<@2>の勝ち".into()));
        assert_eq!(events.len(), 4);
        assert_eq!(press(&games, fake.clone(), "1", &id(1, Action::Charge)).await, private("この対戦はもう終わってるよ"));
    }

    #[tokio::test]
    async fn timing_out_with_no_move_is_a_draw() {
        let (_games, fake) = begin(Duration::from_millis(100)).await;
        tokio::time::sleep(Duration::from_millis(300)).await;
        assert_eq!(fake.sent().last().unwrap().1, "時間切れで引き分け");
    }

    #[tokio::test]
    async fn a_settled_turn_does_not_time_out_later() {
        let (games, fake) = begin(Duration::from_millis(200)).await;
        press(&games, fake.clone(), "1", &id(1, Action::Charge)).await;
        press(&games, fake.clone(), "2", &id(1, Action::Charge)).await;
        settle().await; // turn 2 begins
        press(&games, fake.clone(), "1", &id(2, Action::Bomber)).await;
        press(&games, fake.clone(), "2", &id(2, Action::Charge)).await;
        tokio::time::sleep(Duration::from_millis(400)).await;
        assert!(fake.sent().iter().all(|(_, t)| !t.contains("時間切れ")), "{:?}", fake.sent());
        assert_eq!(fake.sent().last().unwrap().1, "<@1>の勝ち");
    }
}
