package io_monade

case class IO[A](run: () => A) {
  // при запуске выполняем действие и преобразуем его результат
  def map[B](transform: A => B): IO[B] = {
    IO.delay {
      val value = run()
      transform(value)
    }
  }

  // передаём результат первого действия в функцию, которая создаёт второе действие
  def flatMap[B](next: A => IO[B]): IO[B] = {
    IO.delay {
      val value = run()
      val nextAction = next(value)
      nextAction.run()
    }
  }
}

object IO {
  // откладываем вычисление выражения до вызова run()
  def delay[A](action: => A): IO[A] = {
    IO(() => action)
  }
}