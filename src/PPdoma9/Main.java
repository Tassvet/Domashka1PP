package PPdoma9;

class MyPromise<T> {
    private T result;
    private boolean completed = false;

    public synchronized boolean complete(T value) {
        if (completed) {
            return false;
        }

        result = value;
        completed = true;
        notifyAll();

        return true;
    }

    public synchronized T getResult() throws InterruptedException {
        while (!completed) {
            wait();
        }

        return result;
    }

    public synchronized boolean isCompleted() {
        return completed;
    }

    public MyFuture<T> getFuture() {
        return new MyFuture<>(this);
    }
}

class MyFuture<T> {
    private final MyPromise<T> promise;

    public MyFuture(MyPromise<T> promise) {
        this.promise = promise;
    }

    public T get() throws InterruptedException {
        return promise.getResult();
    }

    public boolean isDone() {
        return promise.isCompleted();
    }
}

public class Main {
    public static void main(String[] args) throws InterruptedException {
        MyPromise<Integer> promise = new MyPromise<>();
        MyFuture<Integer> future = promise.getFuture();

        Thread worker = new Thread(() -> {
            System.out.println("Первый поток начал вычисление");

            try {
                Thread.sleep(2000);

                int result = 15 * 4;
                promise.complete(result);

                System.out.println("Первый поток завершил вычисление");
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
        });

        Thread reader = new Thread(() -> {
            try {
                System.out.println("Второй поток ожидает результат");

                int result = future.get();

                System.out.println("Полученный результат: " + result);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
        });

        System.out.println("Результат готов: " + future.isDone());

        reader.start();
        worker.start();

        worker.join();
        reader.join();

        System.out.println("Результат готов: " + future.isDone());

        boolean secondAttempt = promise.complete(100);

        System.out.println("Повторная запись: " + secondAttempt);
        System.out.println("Итоговый результат: " + future.get());
    }
}
