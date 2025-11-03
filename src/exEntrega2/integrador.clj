(ns exEntrega2.integrador
  (:gen-class))

(def NOTA-APROVACAO 7.0)

(defn adicionar-status
  [aluno]
  (assoc aluno :status (if (>= (:nota aluno) NOTA-APROVACAO)
                         "Aprovado"
                         "Reprovado")))

(defn alunos-com-status
  [alunos]
  (map adicionar-status alunos))

(defn calcular-media
  [alunos]
  (if (empty? alunos)
    0.0
    (let [notas (map :nota alunos)
          soma (reduce + notas)]
      (/ soma (count notas)))))

(defn formatar-aluno
  [aluno]
  (format " - Nome: %-15s | Nota: %4.1f | Status: %s"
          (:nome aluno)
          (:nota aluno)
          (:status aluno)))

(defn cadastrar-alunos
  [alunos-atuais]
  (println "\n--- 1. Cadastro de Alunos ---")
  (println "(Deixe o nome em branco e pressione Enter para voltar ao menu)")
  (loop [alunos alunos-atuais]
    (print "Nome do aluno: ")
    (flush)
    (let [nome (read-line)]
      (if (empty? nome)
        (do
          (println "Cadastro finalizado.")
          alunos)
        
        (let [novos-alunos (do
                             (print (str "Nota de " nome ": "))
                             (flush)
                             (try
                               (let [nota (Double/parseDouble (read-line))
                                     novo-aluno {:nome nome :nota nota}]
                                 (println (str "Aluno " nome " (Nota: " nota ") cadastrado!"))
                                 (conj alunos novo-aluno))
                               
                               (catch Exception e
                                 (println "Nota inválida. Aluno não cadastrado. Tente novamente.")
                                 alunos)))] 
          (recur novos-alunos))))))

(defn relatorio-notas
  [alunos]
  (println "\n--- 2. Relatório de Notas ---")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (let [alunos-processados (alunos-com-status alunos)
          aprovados (filter #(= (:status %) "Aprovado") alunos-processados)
          media (calcular-media alunos)]

      (println "\nAlunos Aprovados:")
      (if (empty? aprovados)
        (println "Nenhum aluno foi aprovado.")
        (doseq [aluno aprovados]
          (println (format " - Nome: %s, Nota: %.1f" (:nome aluno) (:nota aluno)))))

      (println "\n------------------------")
      (println (format "Média Geral da Turma: %.2f" media)))))

(defn estatisticas-gerais
  [alunos]
  (println "\n--- 3. Estatísticas Gerais ---")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (let [total-alunos (count alunos)
          alunos-processados (alunos-com-status alunos)
          
          aprovados (count (filter #(= (:status %) "Aprovado") alunos-processados))
          reprovados (- total-alunos aprovados)
          
          notas (map :nota alunos)
          maior-nota (apply max notas)
          menor-nota (apply min notas)
          media (calcular-media alunos)]

      (println "Total de alunos cadastrados:" total-alunos)
      (println "Número de aprovados:" aprovados)
      (println "Número de reprovados:" reprovados)
      (println "------------------------")
      (println (format "Maior nota: %.2f" maior-nota))
      (println (format "Menor nota: %.2f" menor-nota))
      (println (format "Média geral da turma: %.2f" media)))))

(defn buscar-aluno
  [alunos]
  (println "\n--- 4. Buscar Aluno (Desafio) ---")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado para buscar.")
    (do
      (print "Digite o nome (ou parte do nome) do aluno: ")
      (flush)
      (let [nome-busca (.toLowerCase (read-line))
            encontrados (filter #(-> % :nome .toLowerCase (.contains nome-busca)) alunos)]
        
        (if (empty? encontrados)
          (println (str "Nenhum aluno encontrado com o termo '" nome-busca "'."))
          (do
            (println (str "Alunos encontrados (" (count encontrados) "):"))
            (doseq [aluno (alunos-com-status encontrados)]
              (println (formatar-aluno aluno)))))))))

(defn exibir-menu []
  (println "\n=== SISTEMA DE GERENCIAMENTO DE ALUNOS ===")
  (println " 1 - Cadastrar Alunos")
  (println " 2 - Relatório de Notas")
  (println " 3 - Estatísticas Gerais")
  (println " 4 - Buscar Aluno (Desafio)")
  (println " 0 - Sair")
  (print "Escolha uma opção: ")
  (flush))

(defn -main
  [& args]
  (loop [alunos []]
    (exibir-menu)
    (let [opcao (read-line)]
      (cond
        (= opcao "1")
        (recur (cadastrar-alunos alunos))

        (= opcao "2")
        (do (relatorio-notas alunos)
            (recur alunos))

        (= opcao "3")
        (do (estatisticas-gerais alunos)
            (recur alunos))
        
        (= opcao "4")
        (do (buscar-aluno alunos)
            (recur alunos))

        (= opcao "0")
        (println "Saindo... Até logo!")

        :else
        (do (println "\nOpção inválida! Tente novamente.")
            (recur alunos))
        ))))