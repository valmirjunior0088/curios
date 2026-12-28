//! Whose turn it is with what one operation has at a time: each stands behind those asked before it, and what waits so holds no thread.

use {
    curios_abi::Told,
    std::{
        collections::VecDeque,
        future,
        sync::{Arc, Mutex},
        task::{Context, Poll, Waker},
    },
};

/// The operations asked that are not over, in the order they were asked, the first of them having its turn.
#[derive(Default)]
pub struct Turns(Mutex<Queue>);

#[derive(Default)]
struct Queue {
    /// How many have ever been asked, which numbers the next.
    asked: u64,
    /// Each by its number, with who to wake once it is first.
    standing: VecDeque<(u64, Option<Waker>)>,
}

/// Why the lock of a queue is never poisoned.
const QUEUE: &str = "no thread panics while it holds a queue";

impl Turns {
    /// The last place in the queue.
    pub fn stand(self: &Arc<Self>) -> Turn {
        let mut queue = self.0.lock().expect(QUEUE);
        let number = queue.asked;
        queue.asked += 1;
        queue.standing.push_back((number, None));

        Turn {
            turns: Arc::clone(self),
            number,
        }
    }
}

/// An operation's place in the queue, left as this is dropped: the turn is then the next one's.
pub struct Turn {
    turns: Arc<Turns>,
    number: u64,
}

impl Drop for Turn {
    fn drop(&mut self) {
        let next = {
            let mut queue = self.turns.0.lock().expect(QUEUE);
            queue.standing.retain(|(number, _)| *number != self.number);

            queue
                .standing
                .front_mut()
                .and_then(|(_, waker)| waker.take())
        };
        if let Some(next) = next {
            next.wake();
        }
    }
}

impl Turn {
    /// Whether the turn is this operation's.
    pub fn is_first(&self) -> bool {
        let queue = self.turns.0.lock().expect(QUEUE);

        matches!(queue.standing.front(), Some((number, _)) if *number == self.number)
    }

    /// Whether the turn is this operation's, `context`'s waker woken once it may be where it is not.
    fn poll_first(&self, context: &Context<'_>) -> Poll<()> {
        let mut queue = self.turns.0.lock().expect(QUEUE);
        for (place, (number, waker)) in queue.standing.iter_mut().enumerate() {
            if *number == self.number && place > 0 {
                *waker = Some(context.waker().clone());

                return Poll::Pending;
            }
        }

        Poll::Ready(())
    }

    /// Wait for the turn, which a cut waits for too.
    pub async fn comes(&self) {
        future::poll_fn(|context| self.poll_first(context)).await;
    }

    /// Wait for the turn, and say whether it came before `told` was told of a cut.
    pub async fn comes_unless(&self, told: &Told) -> bool {
        future::poll_fn(|context| match told.cut() {
            true => Poll::Ready(false),
            false => self.poll_first(context).map(|()| true),
        })
        .await
    }
}
