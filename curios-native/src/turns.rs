//! Whose turn it is with what one operation has at a time: each stands behind those asked before it, and what waits so holds no thread.

use {
    curios_abi::Told,
    std::{
        collections::VecDeque,
        future,
        sync::{Arc, Mutex},
        task::{Context, Poll, Wake, Waker},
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

    /// Run `then` with the last place in the queue once the turn is its own: here where it is now, and otherwise wherever the turn before it is let go of, whether or not anybody looks.
    pub fn once_first(self: &Arc<Self>, then: impl FnOnce(Turn) + Send + 'static) {
        let turn = self.stand();
        let number = turn.number;
        let begins = Waker::from(Arc::new(Begins(Mutex::new(Some(Box::new(move || {
            then(turn);
        }))))));

        if self
            .poll_first(number, &Context::from_waker(&begins))
            .is_ready()
        {
            begins.wake();
        }
    }

    /// Whether the turn is that of the operation numbered `number`, `context`'s waker woken once it is where it is not.
    fn poll_first(&self, number: u64, context: &Context<'_>) -> Poll<()> {
        let mut queue = self.0.lock().expect(QUEUE);
        for (place, (standing, waker)) in queue.standing.iter_mut().enumerate() {
            if *standing == number && place > 0 {
                *waker = Some(context.waker().clone());

                return Poll::Pending;
            }
        }

        Poll::Ready(())
    }
}

/// What an operation does once its turn comes, done as it is woken, once.
struct Begins(Mutex<Option<Box<dyn FnOnce() + Send>>>);

impl Wake for Begins {
    fn wake(self: Arc<Self>) {
        let begin = self.0.lock().expect(QUEUE).take();
        if let Some(begin) = begin {
            begin();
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

    /// Wait for the turn, and say whether it came before `told` was told of a cut.
    pub async fn comes_unless(&self, told: &Told) -> bool {
        future::poll_fn(|context| match told.cut() {
            true => Poll::Ready(false),
            false => self.turns.poll_first(self.number, context).map(|()| true),
        })
        .await
    }
}
