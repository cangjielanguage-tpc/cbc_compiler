# Бенчмарки

Бенчмарки оценивают влияние инлайнинга на время исполнения CBC-кода и размер полученного `default.cbc`.

Для каждого сценария подготовлены исходный вариант и вариант с ручным инлайнингом.

После настройки SDK все сценарии можно запустить из этого каталога командой `./run_benchmarks.sh`.

## Recursive tree

Этот бенчмарк оценивает эффект инлайнинга рекурсивных вызовов. Сравниваются два варианта обхода  дерева:
`visit` - стандартный рекурсивный обход
`visit_inlined` - вручную раскрыт один уровеь рекурсии: один вызов обрабатывает текущий узел и двух его детей, а рекурсия продолжается с внуков

```cangjie
func visit(tree: Tree): Int64 {
    match (tree) {
        case node: Node =>
            return 1 + visit(node.left) + visit(node.right)
        case _ =>
            return 1
    }
}
```

```cangjie
func visit_inlined(tree: Tree): Int64 {
    var result = 1
    match (tree) {
        case node: Node =>
            match (node.left) {
                case left: Node =>
                    result += 1 + visit_inlined(left.left) + visit_inlined(left.right)
                case _ => result += 1
            }
            match (node.right) {
                case right: Node =>
                    result += 1 + visit_inlined(right.left) + visit_inlined(right.right)
                case _ => result += 1
            }
        case _ => return 1
    }
    return result
}
```

### Time

No inline: 8419 ms

Inline: 6799.6 ms

### Cbc code size

No inline: 54006 bytes

Inline: 54158 bytes


## Arrays

Тест разделяет эффект от инлайнинга двух уровней:

1. `my_abs` вызывается для каждого элемента массива;
2. `compute` вызывается один раз на внешний цикл.

`my_abs` — маленькая функция, поэтому стоимость вызова сопоставима с её полезной работой. `compute`, напротив, содержит цикл по 100 элементам.

Вариант с инлайнингом обеих функций проверяет, даёт ли удаление вызова большей функции дополнительный эффект.

```cangjie
func my_abs(x: Int64): Int64 {
    if (x < 0) { return -x }
    return x
}

func compute(...): Unit {
    for (i in 0..n) {
        let sum = a[i] + b[i] + c[i] + d[i]
        out[i] = my_abs(sum)
    }
}

func main() {
    for (_ in 0..iterations) {
        compute(a, b, c, d, out, arraySize)
    }
}
```

### Time

No inline: 4963.0 ms

Inline (`my_abs`): 4772.7 ms

Inline (`my_abs` + `compute`): 4045.8 ms

Inline with profiler (`my_abs` is allowed) 4726.2 ms

### Cbc code size

No inline: 57822 bytes

Inline (`my_abs`): 57746 bytes

Inline (`my_abs` + `compute`): 57530 bytes

## Large method: complex fast path

`complexFastPath` содержит две ветви. В горячей ветви на каждой итерации выполняется цепочка зависимых арифметических операций с несколькими временными значениями. Холодная ветвь значительно увеличивает функцию и создаёт давление на регистры, но вызов всегда получает `flag = true`. После инлайнинга значение `flag` становится локально известным, что позволяет удалить всю холодную ветвь.

```cangjie
func complexFastPath(data: Array<Int64>, len: Int64, flag: Bool): Int64 {
    var result: Int64 = 0
    if (flag) {
        for (i in 0..len) {
            let x = data[i]
            let t1 = (x * 3 + 7) % modulus
            let t2 = (t1 * 5 + x + 11) % modulus
            let t3 = (t2 * 7 - t1 + modulus) % modulus
            let t4 = (t3 + result * 3 + i) % modulus
            result = (t4 * 11 + t2) % modulus
        }
    } else {
        // cold code
    }
    return result
}

for (iteration in 0..iterations) {
    data[0] = iteration % 1000
    complexFastPath(data, dataSize, true)
}
```

### Time

No inline: 8559 ms

Inline with cold path: 8283.6 ms

Inline: 8274.5 ms

### Cbc Cbc code size

No inline: 56774 bytes

Inline with cold path: 56734 bytes

Inline: 56062 bytes

## Large method: simple fast path

Структура функции такая же как в `complexFastPath`: `flag` всегда равен `true`, а холодная ветвь содержит несколько одновременно живых аккумуляторов. Отличие в горячем пути: он короткий, линейный и использует только один аккумулятор.

В тестах сравниваются два варианта инлайнига: в первом нет специализации переменной `flag`, а значит и нет удаления проверки условия, сохраняется недостижимый код в ветке else; во втором варианте учитывается известное значение `flag = true`, поэтому проверка условия и недостижимый код удаляются. Такое разделение позволяет отдельно оценить эффект устранения вызова функции и дополнительный эффект специализации с удалением холодного пути.

```cangjie
func simpleFastPath(imm: Int64, data: Array<Int64>, len: Int64, flag: Bool): Int64 {
    var result: Int64 = 0
    if (flag) {
        var i: Int64 = 0
        while (i < len) {
            result += data[i] + imm
            i++
        }
    } else {
        // cold code
    }
    return result
}

func main() {
    let imm: Int64 = 7
    simpleFastPath(imm, data, dataSize, true)
}
```

### Time

No inline: 4960.6 ms

Inline without specialization: 4554.1 ms

Inline with specialization: 4507.9 ms

### Cbc code size

No inline: 56454 bytes

Inline without specialization: 56398 bytes

Inline with specialization: 55882 bytes

## Вывод

При инлайнинге:
- сокращается число частых вызовов;
- становятся доступны специализация по константам и удаление недостижимого кода.

В строках `with-inliner` перенос сохранений регистров в caller включён, в `with-inliner-no-promotion` отключён (`cbc.inlining.promote.caller.saves=false`). Среднее время `regular` и ручных вариантов между сериями изменилось менее чем на 1% во всех тестах, поэтому для них приведены только результаты первой серии. Выигрыш рассчитан относительно `regular` своей серии. Время `regular` второй серии указано в пояснении под каждой таблицей.

### Recursive tree

| Вариант | Время, мс | Размер CBC, байт | Выигрыш |
| --- | ---: | ---: | ---: |
| `regular` | 8199,8 | 106711 | 0,00% |
| `manual inlined` | 6803,1 | 106847 | 17,03% |
| `with-inliner-with-promotion` | 7332,4 | 106711 | 10,58% |
| `with-inliner-no-promotion` | 7361,2 | 106711 | 10,49% |

- **Ручной инлайнинг:** `visit_inlined` обрабатывает узел и его детей за один вызов. Рекурсивные вызовы нужны только для перехода к внукам.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=true:** инлайнер раскрывает обе рекурсивные точки в `visit` на один уровень. Число вызовов тоже сокращается, но остаются затраты на сохранение и восстановление регистров на границах вставок.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=false:** выигрыш почти тот же (10,49%). При вставке `visit` в саму себя наборы регистров caller и callee совпадают, поэтому переносить нечего.

### Arrays

| Вариант | Время, мс | Размер CBC, байт | Выигрыш |
| --- | ---: | ---: | ---: |
| `regular` | 4582,8 | 110727 | 0,00% |
| `manual abs-inlined` | 4406,2 | 110691 | 3,85% |
| `manual abs-compute-inlined` | 4436,7 | 110515 | 3,19% |
| `with-inliner-with-promotion` | 4392,7 | 110727 | 4,15% |
| `with-inliner-no-promotion` | 4396,7 | 110727 | 4,22% |

- **Ручной инлайнинг:** основной выигрыш даёт устранение 20 млн вызовов `my_abs`. Вставка `compute` убирает ещё 200 тыс. вызовов, но добавляет обращения к стеку во внутреннем цикле. В результате она немного медленнее `abs-inlined`.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=true:** инлайнер вставляет `my_abs` в `compute`, затем `compute` в `run`. При этом сохраняется исходное распределение регистров внутри `compute`, а состояние внешнего цикла сохраняется один раз на 100 элементов.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=false:**  выигрыш почти тот же

### Large method: complex fast path

| Вариант | Время, мс | Размер CBC, байт | Выигрыш |
| --- | ---: | ---: | ---: |
| `regular` | 9446,7 | 109595 | 0,00% |
| `manual inlinedWithColdPath` | 9662,1 | 109579 | -2,28% |
| `manual inlined` | 9684,9 | 108811 | -2,52% |
| `with-inliner-with-promotion` | 9419,0 | 109595 | 0,29% |
| `with-inliner-no-promotion` | 9444,6 | 109595 | 0,19% |

- **Ручной инлайнинг:** в обоих вариантах на каждый элемент добавляются две записи в стек и три чтения. На 100 млн элементов эти операции, вероятно, перевешивают экономию от устранения 1 млн вызовов `complexFastPath`.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=true:** Новых обращений к стеку во внутреннем цикле нет, но на каждые 100 элементов остаются сохранение и восстановление шести регистров, обнуление 256 байт и проверка `flag`. Время почти не меняется.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=false:** выигрыш такой же малый (0,19%). `run` уже использует все шесть регистров `complexFastPath`, поэтому в обоих режимах они сохраняются на границе вставки.

### Large method: simple fast path

| Вариант | Время, мс | Размер CBC, байт | Выигрыш |
| --- | ---: | ---: | ---: |
| `regular` | 4793,1 | 109123 | 0,00% |
| `manual inlinedWithColdPath` | 4871,1 | 109079 | -1,63% |
| `manual inlined` | 4794,7 | 108627 | -0,03% |
| `with-inliner-with-promotion` | 4779,4 | 109123 | 0,29% |
| `with-inliner-no-promotion` | 4791,6 | 109123 | -0,04% |

- **Ручной инлайнинг:** индекс внутреннего цикла записывается в стек и загружается обратно на каждом элементе. Без специализации время растёт, а удаление проверки `flag` и холодной ветви возвращает его почти к уровню `regular`.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=true:** индекс остаётся в регистре. На каждые 100 элементов устраняется один вызов, но сохраняются проверка `flag`, обнуление 152 байт и работа с шестью сохраняемыми регистрами. Итоговый эффект мал.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=false:** время практически совпадает с `regular`. Все шесть регистров `simpleFastPath` используются и в `run`, поэтому отключение переноса не меняет число сохранений.

### Nonvolatile registers

| Вариант | Время, мс | Размер CBC, байт | Выигрыш |
| --- | ---: | ---: | ---: |
| `regular` | 4373,6 | 105735 | 0,00% |
| `manual inlined` | 3836,8 | 105623 | 12,27% |
| `with-inliner-with-promotion` | 3905,0 | 105735 | 10,71% |
| `with-inliner-no-promotion` | 4236,7 | 105735 | 3,41% |

- **Ручной инлайнинг:** устраняются 53 млн вызовов короткой `mix`. Компилятор распределяет регистры для всей `run`, поэтому на каждой итерации не нужно отдельно сохранять и восстанавливать регистры `mix`.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=true:** из шести регистров `mix` исходная `run` использует только `IR8`-`IR10`. Инлайнер переносит сохранение `IR11`-`IR13` на вход в `run`, а восстановление на выход. На каждой итерации остаются три пары сохранения и восстановления вместо шести.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=false:** на каждой из 53 млн итераций сохраняются и восстанавливаются все шесть регистров. Устранение вызова `mix` по-прежнему даёт выигрыш, но он снижается с 10,71% до 3,41%.

### Max nonvolatile registers

| Вариант | Время, мс | Размер CBC, байт | Выигрыш |
| --- | ---: | ---: | ---: |
| `regular` | 4998,6 | 106195 | 0,00% |
| `manual inlined` | 4817,9 | 106091 | 3,62% |
| `with-inliner-with-promotion` | 4744,0 | 106195 | 5,09% |
| `with-inliner-no-promotion` | 5120,2 | 106195 | -1,45% |

- **Ручной инлайнинг:** устраняются 18 млн вызовов `mix`, но вычисления по-прежнему требуют всех доступных non-volatile регистров и временных стековых слотов. Выигрыш меньше, чем в предыдущем тесте.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=true :** из 13 регистров `mix` инлайнер переносит сохранение и восстановление десяти (`IR10`-`IR13` и `FR9`-`FR14`) на границы `run`. На каждой итерации остаются только три пары для `IR8`, `IR9` и `FR8`.
- **Runtime-инлайнинг cbc.inlining.promote.caller.saves=false:** на каждой из 18 млн итераций сохраняются и восстанавливаются 13 регистров вместо трёх. Эти затраты перевешивают экономию от устранения вызова `mix`: вместо выигрыша 5,09% получаем замедление на 1,45%.
