package net.metrosystems.ufm.sendmessage.entity

case class JsonMessageEntity(
  var messageId: Int,
  var puarList: java.util.ArrayList[Puar],
  var targetPuars: java.util.ArrayList[TargetPuar],
  var isBuyer: String,
  var isStores: String,
  var relaventDate: String,
  var storesList: java.util.ArrayList[Store],
  var priority: String,
  var headLine: String,
  var message: String,
  var from: String 
  //{"list":{"messageId":1,"puarList":{"118":true,"117":false,"116":true,"115":false},"isBuyer":false,"isStores":true,"relaventDate":"20.03.2019","storesList":{"1":false,"2":true,"3":false,"4":true,"5":false,"6":true},"priority":"2","headLine":"headLine2","message":"message2"}}
  )

case class Store(
  var sid: String,
  var isread: String)

case class Puar(
  var puar: String,
  var isread: String)
case class TargetPuar(targetPuar:String)
    
