;;; me-day-sample.el --- An invented day for tests and shots -*- lexical-binding: t -*-

;; This file is not part of GNU Emacs.
;; It is licensed like the rest of this configuration (MIT), see LICENSE.

;;; Commentary:

;; The data plist of an invented day, the one of the reference pictures of
;; the panel.  The drawing tests and `make shot' use it.

;;; Code:

(defconst me/day-sample ;> every name is invented; all targets are nil
  '(:minute 642
    :date "2026-12-24"
    :all-day nil
    :events ((:title "Daily do time" :start 540 :end 570 :target nil)
             (:title "Alinhamento de produto" :start 690 :end 720 :target nil)
             (:title "Revisão de arquitetura" :start 840 :end 900 :target nil)
             (:title "Entrevista" :start 870 :end 930 :target nil)
             (:title "1:1 semanal" :start 1020 :end 1050 :target nil))
    :focus ((:title "Atualizar dependências" :project "loja-web" :start 495 :end 531 :target nil)
            (:title "Corrigir cálculo de frete" :project "loja-web" :start 572 :end 634 :target nil))
    :runs ((:title "checkout-v2" :start 510)
           (:title "relatorios" :start 605))
    :closed ((:title "Atualizar dependências" :minute 531 :target nil)
             (:title "Responder dúvida do suporte" :minute 584 :target nil)
             (:title "Publicar a versão" :minute 618 :target nil))
    :queue ((:title "Corrigir cálculo de frete" :project "loja-web" :reason "agendada para ontem" :target nil :key "loja-web.org::Corrigir cálculo de frete")
            (:title "Revisar MR do checkout" :project "loja-web" :reason "marco vence em 6 dias" :target nil :key "loja-web.org::Revisar MR do checkout")
            (:title "Escrever spec de relatórios" :project "relatórios" :reason "prioridade A" :target nil :key "relatorios.org::Escrever spec de relatórios")
            (:title "Responder fornecedor" :project "compras" :reason "próxima de compras" :target nil :key "compras.org::Responder fornecedor")
            (:title "Migrar tabela de clientes" :project "clientes" :reason "próxima de clientes" :target nil :key "clientes.org::Migrar tabela de clientes"))
    :more-today 0
    :needs ((:title "checkout-v2" :detail "agente espera você" :level alert :target nil)
            (:title "3 perguntas" :detail "OpenSpec · esperam sua resposta" :level notice :count 3 :target nil)
            (:title "relatorios" :detail "agente terminou" :level notice :target nil)
            (:title "Acesso ao painel do fornecedor" :detail "WAIT · compras" :level quiet :target nil))
    :milestones ((:title "Checkout novo" :done 13 :total 21 :detail "6 dias · em risco · fim em 02/01" :level risk :target nil)
                 (:title "Relatórios 2.0" :done 8 :total 10 :detail "12 dias · no ritmo" :target nil)
                 (:title "Migração de clientes" :done 3 :total 16 :detail "25 dias · no ritmo" :target nil)
                 (:title "Portal de parceiros" :done 0 :total 9 :detail "sem prazo · não termina" :target nil))
    :sprint (:day 4 :closed 17)
    :balance (:from "2026-12-07" :before 143 :open 138)
    :heat (0 4 3 0 2 0 0 3 0 0 0 1 0 0 0 1 0 2 1 0 0 2 0 4 0 3 0 0
           1 0 0 0 2 0 0 2 1 0 5 0 0 0 3 0 0 0 4 0 2 0 0 1 0 3 0 0
           0 2 1 0 4 0 0 2 0 1 0 3 0 0 1 0 2 0 1 3 0 2 1 3 2 nil nil nil))
  "The data plist of the invented day of the reference pictures.")

(provide 'me-day-sample)
;;; me-day-sample.el ends here
